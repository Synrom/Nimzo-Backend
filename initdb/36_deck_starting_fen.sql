-- Decks whose cards start from a custom position (endgames, puzzles) cannot be
-- previewed by replaying moves from the initial position. Keep the starting FEN
-- of the first such card on the deck, and keep those cards out of the move
-- prefix: clients replay starting_position from the initial position, and an
-- illegal move there throws.
--
-- Apply before deploying the search code that reads decks.starting_fen.
BEGIN;

ALTER TABLE decks
  ADD COLUMN IF NOT EXISTS starting_fen VARCHAR(92);

-- NULL for cards that start from the standard initial position.
CREATE OR REPLACE FUNCTION custom_card_fen(p_fen VARCHAR)
RETURNS VARCHAR
LANGUAGE SQL
IMMUTABLE
AS $$
SELECT CASE
  WHEN trim(COALESCE(p_fen, '')) = '' THEN NULL
  WHEN trim(p_fen) = 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq -' THEN NULL
  WHEN trim(p_fen) LIKE 'rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - %' THEN NULL
  ELSE trim(p_fen)
END;
$$;

-- First custom starting position of a deck, or NULL as soon as the deck also
-- holds cards from the initial position: those decks keep the move preview.
CREATE OR REPLACE FUNCTION deck_starting_fen(p_user_deck_id VARCHAR(250))
RETURNS VARCHAR
LANGUAGE SQL
STABLE
AS $$
SELECT CASE
  WHEN EXISTS (
    SELECT 1 FROM user_card_views ucv
    WHERE ucv.user_deck_id = p_user_deck_id
      AND custom_card_fen(ucv.fen) IS NULL
  ) THEN NULL
  ELSE (
    SELECT custom_card_fen(ucv.fen)
    FROM user_card_views ucv
    WHERE ucv.user_deck_id = p_user_deck_id
    ORDER BY ucv.created_at, ucv.id
    LIMIT 1
  )
END;
$$;

CREATE OR REPLACE FUNCTION common_moves_prefix(p_user_deck_id VARCHAR(250), p_max_plies INTEGER DEFAULT 6)
RETURNS VARCHAR
LANGUAGE SQL
STABLE
AS $$
WITH move_arrays AS (
  SELECT regexp_split_to_array(trim(ucv.moves), '[[:space:]]+') AS toks
  FROM user_card_views ucv
  WHERE ucv.user_deck_id = p_user_deck_id
    AND trim(ucv.moves) <> ''
    AND custom_card_fen(ucv.fen) IS NULL
),
bounds AS (
  SELECT
    COUNT(*) AS deck_rows,
    LEAST(COALESCE(MIN(cardinality(toks)), 0), GREATEST(p_max_plies, 0)) AS max_idx
  FROM move_arrays
),
positions AS (
  SELECT gs AS idx
  FROM bounds b
  JOIN generate_series(1, b.max_idx) gs ON TRUE
  WHERE b.deck_rows > 0
),
token_checks AS (
  SELECT
    p.idx,
    MIN(ma.toks[p.idx]) AS token,
    COUNT(DISTINCT ma.toks[p.idx]) = 1 AS all_same
  FROM positions p
  JOIN move_arrays ma ON TRUE
  GROUP BY p.idx
),
first_mismatch AS (
  SELECT COALESCE(MIN(idx), 2147483647) AS mismatch_idx
  FROM token_checks
  WHERE NOT all_same
)
SELECT COALESCE(string_agg(tc.token, ' ' ORDER BY tc.idx), '')
FROM token_checks tc
CROSS JOIN first_mismatch fm
WHERE tc.all_same
  AND tc.idx < fm.mismatch_idx;
$$;

CREATE OR REPLACE FUNCTION trg_user_card_views_refresh_decks()
RETURNS TRIGGER
LANGUAGE plpgsql
AS $$
DECLARE
  card_fen VARCHAR := custom_card_fen(NEW.fen);
BEGIN
  UPDATE decks d
  SET
    num_cards_total = d.num_cards_total + 1,
    starting_position = CASE
      WHEN card_fen IS NOT NULL THEN d.starting_position
      WHEN d.num_cards_total <= 0 THEN first_n_moves(NEW.moves, 6)
      ELSE common_moves_prefix_two(d.starting_position, NEW.moves, 6)
    END,
    starting_fen = CASE
      WHEN card_fen IS NULL THEN NULL
      ELSE COALESCE(d.starting_fen, deck_starting_fen(NEW.user_deck_id))
    END,
    last_modified = CURRENT_TIMESTAMP
  WHERE d.user_deck_id = NEW.user_deck_id;

  RETURN NEW;
END;
$$;

CREATE OR REPLACE FUNCTION trg_decks_initialize_starting_fen()
RETURNS TRIGGER
LANGUAGE plpgsql
AS $$
BEGIN
  UPDATE decks d
  SET starting_fen = deck_starting_fen(NEW.user_deck_id)
  WHERE d.id = NEW.id;
  RETURN NEW;
END;
$$;

DROP TRIGGER IF EXISTS decks_initialize_starting_fen_trigger ON decks;
CREATE TRIGGER decks_initialize_starting_fen_trigger
AFTER INSERT OR UPDATE OF user_deck_id ON decks
FOR EACH ROW
EXECUTE FUNCTION trg_decks_initialize_starting_fen();

-- Backfill only decks that contain custom positions.
UPDATE decks d
SET
  starting_fen = deck_starting_fen(d.user_deck_id),
  starting_position = common_moves_prefix(d.user_deck_id, 6)
WHERE d.user_deck_id IN (
  SELECT ucv.user_deck_id
  FROM user_card_views ucv
  WHERE custom_card_fen(ucv.fen) IS NOT NULL
);

COMMIT;
