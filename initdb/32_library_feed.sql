-- Apply with psql in autocommit mode before updating the API and mobile app.

ALTER TABLE user_deck_views ADD COLUMN IF NOT EXISTS catalog_deck_id integer;
ALTER TABLE deck_ratings ADD COLUMN IF NOT EXISTS review_text varchar(1000);

-- The cards API counts first-page download requests for current and legacy
-- clients. A sync or deletion of a local copy must never rebuild that counter.
DROP TRIGGER IF EXISTS user_deck_views_refresh_downloads_trigger ON user_deck_views;

-- Seed a newly published catalog entry from pre-existing legacy copies.
-- All subsequent metadata refreshes preserve the cumulative download total.
CREATE OR REPLACE FUNCTION trg_decks_initialize_metadata()
RETURNS TRIGGER
LANGUAGE plpgsql
AS $$
BEGIN
  UPDATE decks d
  SET
    num_cards_total = (
      SELECT COUNT(*)::integer
      FROM user_card_views ucv
      WHERE ucv.user_deck_id = NEW.user_deck_id
    ),
    starting_position = common_moves_prefix(NEW.user_deck_id, 6),
    download_count = CASE WHEN TG_OP = 'INSERT' THEN (
      SELECT COUNT(*)::bigint
      FROM user_deck_views udv
      WHERE udv.is_author = FALSE AND udv.user_id <> NEW.author
        AND (
          udv.source_user_deck_id = NEW.user_deck_id
          OR (
            COALESCE(udv.source_user_deck_id, '') = ''
            AND RIGHT(udv.id, LENGTH(NEW.user_deck_id)) = NEW.user_deck_id
          )
        )
    ) ELSE d.download_count END,
    rating_sum = COALESCE((
      SELECT SUM(dr.rating)::integer
      FROM deck_ratings dr
      WHERE dr.deck_id = NEW.id
    ), 0),
    rating_count = (
      SELECT COUNT(*)::bigint
      FROM deck_ratings dr
      WHERE dr.deck_id = NEW.id
    ),
    rating_avg = (
      SELECT ROUND(AVG(dr.rating)::numeric, 1)::double precision
      FROM deck_ratings dr
      WHERE dr.deck_id = NEW.id
    ),
    last_modified = CURRENT_TIMESTAMP
  WHERE d.id = NEW.id;
  RETURN NEW;
END;
$$;

-- Recover only existing source links. Copies without provenance stay unassigned.
UPDATE user_deck_views v SET catalog_deck_id = d.id, last_modified = CURRENT_TIMESTAMP
FROM decks d WHERE NOT v.is_author AND v.catalog_deck_id IS NULL
  AND v.source_user_deck_id = d.user_deck_id;

-- Keep catalog IDs on offline copies even if their original is later deleted.
CREATE INDEX CONCURRENTLY IF NOT EXISTS library_studied_copies
  ON user_deck_views (catalog_deck_id, user_id)
  WHERE NOT is_author AND num_cards_learnt > 0;
CREATE INDEX CONCURRENTLY IF NOT EXISTS library_onboarding_activity
  ON onboarding_interactions (onboarding_session_id, kind, occurred_ms)
  WHERE kind IN ('download', 'deck_line');
