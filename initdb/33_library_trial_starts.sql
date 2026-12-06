-- Build the new snapshot before swapping so readers can keep using the old ranking.
BEGIN;
CREATE MATERIALIZED VIEW library_deck_rank_next AS
WITH studied_users AS (
  SELECT coalesce(v.catalog_deck_id, legacy.id) AS deck_id, v.user_id,
         max(least(v.num_cards_learnt, 20)) AS cards
  FROM user_deck_views v
  LEFT JOIN decks legacy ON v.catalog_deck_id IS NULL AND legacy.user_deck_id = v.source_user_deck_id
  WHERE NOT v.is_author AND v.num_cards_learnt > 0
  GROUP BY 1, 2
), study AS (
  SELECT d.id, sum(ln(1 + u.cards)) AS points
  FROM studied_users u JOIN decks d ON d.id = u.deck_id AND d.author <> u.user_id
  GROUP BY d.id
), purchases AS (
  SELECT payload, payload->>'store' AS store,
         coalesce(payload->>'original_transaction_id', payload->>'transaction_id') AS subscription,
         (payload->>'purchased_at_ms')::numeric AS purchased_ms
  FROM onboarding_revenuecat_events
  WHERE payload->>'environment' = 'PRODUCTION'
    AND payload->>'type' IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE','RENEWAL')
), first_payment AS (
  SELECT store, subscription, min(purchased_ms) AS paid_ms
  FROM purchases WHERE (payload->>'price')::numeric > 0 GROUP BY 1, 2
), starts AS (
  SELECT p.*, coalesce(p.payload->>'original_app_user_id', p.payload->>'app_user_id') AS buyer,
         CASE WHEN f.paid_ms >= p.purchased_ms OR (p.payload->>'price')::numeric > 0
              THEN 1.0 ELSE 0.5 END AS weight
  FROM purchases p LEFT JOIN first_payment f USING (store, subscription)
  WHERE p.payload->>'type' IN ('INITIAL_PURCHASE','NON_RENEWING_PURCHASE')
    AND (f.paid_ms >= p.purchased_ms OR (p.payload->>'price')::numeric > 0
         OR (p.payload->>'type' = 'INITIAL_PURCHASE' AND p.payload->>'period_type' = 'TRIAL'))
), buyers AS (
  -- Prefer the exact checkout session. Older clients can match a claimed
  -- session by a verified RevenueCat identity, never by IP or timestamp alone.
  SELECT payload->>'onboarding_session_id' AS session, buyer, purchased_ms AS started_ms, weight
  FROM starts WHERE payload->>'onboarding_session_id' IS NOT NULL
  UNION
  SELECT a.onboarding_session_id, p.buyer, p.purchased_ms, p.weight
  FROM starts p CROSS JOIN LATERAL (
    SELECT p.payload->>'app_user_id' AS identity UNION SELECT p.payload->>'original_app_user_id'
    UNION SELECT jsonb_array_elements_text(coalesce(nullif(p.payload->'aliases','null'), '[]'))
  ) ids
  JOIN anonymous_onboarding_progress a ON a.claimed_by_user = ids.identity
  WHERE p.payload->>'onboarding_session_id' IS NULL
), attributed_downloads AS (
  SELECT b.buyer, b.session, d.id, i.visit, min(b.started_ms) AS checkout_ms, max(b.weight) AS weight
  FROM buyers b JOIN onboarding_interactions i ON i.onboarding_session_id = b.session
  JOIN decks d ON d.id = (i.detail->>'index')::bigint
  WHERE i.kind = 'download' AND i.detail->>'outcome' = 'saved'
    AND i.occurred_ms BETWEEN b.started_ms - 30::bigint*86400000 AND b.started_ms
  GROUP BY b.buyer, b.session, d.id, i.visit
), explored_positions AS (
  -- A visit is one deck-detail route instance. Count branch endpoints, so
  -- advancing through eight moves of one variation still counts as one line.
  SELECT p.id, p.buyer, l.detail->>'fen' AS fen,
         (l.detail->>'position')::bigint AS depth,
         lag((l.detail->>'position')::bigint, 1, 0) OVER visit_order AS prev_depth,
         lead((l.detail->>'position')::bigint) OVER visit_order AS next_depth
  FROM attributed_downloads p JOIN onboarding_interactions l ON l.onboarding_session_id = p.session
    AND l.visit = p.visit AND l.screen = 'OnboardingDeckLook' AND l.kind = 'board_position'
    AND l.occurred_ms <= p.checkout_ms
  WINDOW visit_order AS (PARTITION BY p.id, p.buyer, p.session, p.visit ORDER BY l.seq)
), explored_branches AS (
  SELECT id, buyer, count(DISTINCT fen) AS branches FROM explored_positions
  WHERE depth > prev_depth AND (next_depth IS NULL OR next_depth <= depth)
  GROUP BY id, buyer
), engagement AS (
  SELECT p.id, p.buyer, max(p.weight) AS weight, count(DISTINCT (l.detail->>'moves', l.detail->>'fen'))
         FILTER (WHERE length(l.detail->>'moves') > 0) AS lines
  FROM attributed_downloads p LEFT JOIN onboarding_interactions l ON l.onboarding_session_id = p.session
    AND l.kind = 'deck_line' AND l.detail->>'index' = p.id::text
    AND l.occurred_ms <= p.checkout_ms
  GROUP BY p.id, p.buyer
), conversion AS (
  SELECT id, sum(weight * (0.25 + 2 * ln(1 + least(10, greatest(lines, coalesce(branches,0)))))) AS points
  FROM engagement LEFT JOIN explored_branches USING (id, buyer) GROUP BY id
)
SELECT d.id AS deck_id, row_number() OVER (ORDER BY
    coalesce(study.points,0) + coalesce(conversion.points,0) DESC,
    (d.rating_sum + 15.0) / (d.rating_count + 5.0) DESC,
    d.download_count DESC, d.created_at DESC, d.id) AS position
FROM decks d LEFT JOIN study ON study.id = d.id LEFT JOIN conversion ON conversion.id = d.id
WHERE d.is_public AND d.num_cards_total > 0;

CREATE UNIQUE INDEX library_rank_next_deck ON library_deck_rank_next(deck_id);
CREATE INDEX library_rank_next_position ON library_deck_rank_next(position);

DROP MATERIALIZED VIEW IF EXISTS library_deck_rank;
ALTER MATERIALIZED VIEW library_deck_rank_next RENAME TO library_deck_rank;
ALTER INDEX library_rank_next_deck RENAME TO library_rank_deck;
ALTER INDEX library_rank_next_position RENAME TO library_rank_position;
COMMIT;
