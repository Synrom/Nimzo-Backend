-- Additive. The v1 experiment rows and all legacy routes remain independent.
BEGIN;
INSERT INTO experiments (experiment_key, status, default_variant)
VALUES ('learn_access_v1', 'active', 'A') ON CONFLICT DO NOTHING;
INSERT INTO experiment_variants (experiment_key, variant_key, weight)
SELECT 'learn_access_v1', arm, 25 FROM unnest(ARRAY['A','B','C','D']) arm
ON CONFLICT DO NOTHING;

CREATE TABLE IF NOT EXISTS learning_config (
    singleton boolean PRIMARY KEY DEFAULT true CHECK (singleton),
    revision int NOT NULL DEFAULT 1 CHECK (revision > 0),
    starts_at timestamptz NOT NULL DEFAULT now(),
    min_ios int NOT NULL DEFAULT 0,
    min_android int NOT NULL DEFAULT 0,
    enrollment_percent smallint NOT NULL DEFAULT 10 CHECK (enrollment_percent BETWEEN 0 AND 100),
    incremental_override boolean,
    free_override boolean,
    endgames boolean NOT NULL DEFAULT false,
    rollback boolean NOT NULL DEFAULT false
);
INSERT INTO learning_config DEFAULT VALUES ON CONFLICT DO NOTHING;

-- An install keeps its cohort even when it starts a new onboarding session.
-- Inactive holdouts remain holdouts when rollout increases. QA is separate.
CREATE TABLE IF NOT EXISTS learning_installs (
    install_id varchar(128) PRIMARY KEY,
    session_id varchar(128) NOT NULL,
    platform text NOT NULL CHECK(platform IN ('ios','android')),
    build varchar(128) NOT NULL,
    variant text NOT NULL CHECK(variant IN ('A','B','C','D')),
    enrolled boolean NOT NULL,
    test boolean NOT NULL,
    revision int NOT NULL,
    assigned_at timestamptz NOT NULL DEFAULT now(),
    starter_deck_id int REFERENCES decks(id) ON DELETE SET NULL
);
CREATE INDEX IF NOT EXISTS learning_install_session_idx ON learning_installs(session_id);
CREATE INDEX IF NOT EXISTS learning_install_starter_idx ON learning_installs(starter_deck_id)
    WHERE starter_deck_id IS NOT NULL;

-- Events may arrive before bootstrap or after rollbacks. Do not create synthetic
-- assignments for them or count their self-reported arm in cohort denominators.
CREATE TABLE IF NOT EXISTS learning_events (
    install_id varchar(128) NOT NULL,
    event_id varchar(128) NOT NULL,
    session_id varchar(128) NOT NULL,
    platform text NOT NULL CHECK(platform IN ('ios','android')),
    build varchar(128) NOT NULL,
    variant text NOT NULL CHECK(variant IN ('A','B','C','D')),
    name varchar(64) NOT NULL,
    occurred_at timestamptz NOT NULL,
    received_at timestamptz NOT NULL DEFAULT now(),
    detail jsonb NOT NULL CHECK(jsonb_typeof(detail)='object'),
    PRIMARY KEY (install_id, event_id)
);
CREATE INDEX IF NOT EXISTS learning_events_visit_idx ON learning_events(install_id,occurred_at);
CREATE INDEX IF NOT EXISTS learning_events_receipt_idx ON learning_events(received_at);

CREATE OR REPLACE FUNCTION learning_bootstrap(
    iid text, sid text, os text, build_id text, eligible boolean, testing boolean, forced text
) RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE
    cfg learning_config%ROWTYPE;
    rec learning_installs%ROWTYPE;
    chosen text;
    include_install boolean;
    enabled boolean;
BEGIN
    SELECT * INTO STRICT cfg FROM learning_config;
    SELECT * INTO rec FROM learning_installs WHERE install_id=iid;
    IF NOT FOUND THEN
        include_install := testing OR (
            eligible AND NOT cfg.rollback AND now()>=cfg.starts_at
            AND (CASE WHEN build_id ~ '^[0-9]{1,9}$' THEN build_id::int ELSE 0 END)
                >= (CASE WHEN os='ios' THEN cfg.min_ios ELSE cfg.min_android END)
            AND abs(hashtext('enroll:'||iid)::bigint)%100 < cfg.enrollment_percent
            AND EXISTS (SELECT 1 FROM experiments WHERE experiment_key='learn_access_v1' AND status='active')
        );
        IF testing AND forced IS NOT NULL THEN
            chosen := forced;
        ELSIF include_install THEN
            WITH weights AS (
                SELECT variant_key, sum(weight) OVER (ORDER BY variant_key) AS upper_edge,
                       sum(weight) OVER () AS total
                FROM experiment_variants WHERE experiment_key='learn_access_v1'
                    AND variant_key IN ('A','B','C','D') AND weight>0
            )
            SELECT variant_key INTO chosen FROM weights
            WHERE abs(hashtext('arm:'||iid)::bigint)%total < upper_edge
            ORDER BY upper_edge LIMIT 1;
        END IF;
        INSERT INTO learning_installs(install_id, session_id, platform, build, variant, enrolled, test, revision)
        VALUES (iid,sid,os,build_id,coalesce(chosen,'A'),include_install AND chosen IS NOT NULL,testing,cfg.revision)
        ON CONFLICT DO NOTHING;
        SELECT * INTO STRICT rec FROM learning_installs WHERE install_id=iid;
    END IF;
    enabled := rec.enrolled AND NOT cfg.rollback;
    RETURN jsonb_build_object(
        'variant',rec.variant,'revision',cfg.revision,'active',enabled,
        'incremental',enabled AND coalesce(cfg.incremental_override,rec.variant IN ('C','D')),
        'free_starter',rec.starter_deck_id IS NOT NULL OR
            (enabled AND coalesce(cfg.free_override,rec.variant IN ('B','D'))),
        'endgames',enabled AND cfg.endgames,'starter_deck_id',rec.starter_deck_id
    );
END $$;

-- Lock only this install. Two racing requests can never bind different decks.
-- Read the featured card by PK, and at most 16 indexed candidates for a reply.
CREATE OR REPLACE FUNCTION learning_starter(iid text, requested int)
RETURNS jsonb LANGUAGE plpgsql AS $$
DECLARE
    rec learning_installs%ROWTYPE;
    cfg learning_config%ROWTYPE;
    deck decks%ROWTYPE;
    cards jsonb;
BEGIN
    SELECT * INTO rec FROM learning_installs WHERE install_id=iid FOR UPDATE;
    IF NOT FOUND THEN RETURN NULL; END IF;
    IF rec.starter_deck_id IS NULL THEN
        SELECT * INTO STRICT cfg FROM learning_config;
        IF cfg.rollback OR NOT rec.enrolled OR NOT coalesce(cfg.free_override,rec.variant IN ('B','D'))
        THEN RETURN NULL; END IF;
    END IF;
    SELECT * INTO deck FROM decks
        WHERE id=coalesce(rec.starter_deck_id,requested) AND is_public FOR SHARE;
    IF NOT FOUND THEN RETURN NULL; END IF;
    WITH featured AS (
        SELECT id,moves,title,color,fen,likelihood FROM user_card_views
        WHERE id=deck.featured_card_id AND user_deck_id=deck.user_deck_id
    ), candidates AS (
        SELECT id,moves,title,color,fen,likelihood FROM user_card_views
        WHERE user_deck_id=deck.user_deck_id ORDER BY id LIMIT 16
    ), selected AS (
        SELECT *,true AS featured FROM featured
        UNION ALL
        SELECT *,false FROM candidates c
        WHERE NOT EXISTS (SELECT 1 FROM featured f WHERE f.moves=c.moves
                           AND f.fen IS NOT DISTINCT FROM c.fen AND f.color=c.color)
        ORDER BY featured DESC, likelihood DESC NULLS LAST, id LIMIT 2
    )
    SELECT jsonb_agg(jsonb_strip_nulls(to_jsonb(s)-'featured'-'id')
                     ORDER BY s.featured DESC,s.likelihood DESC NULLS LAST,s.id)
    INTO cards FROM selected s;
    IF cards IS NULL THEN RETURN NULL; END IF;
    IF rec.starter_deck_id IS NULL THEN
        UPDATE learning_installs SET starter_deck_id=deck.id WHERE install_id=iid;
    END IF;
    RETURN jsonb_build_object('starter_deck_id',deck.id,'name',deck.name,'cards',cards);
END $$;
COMMIT;
