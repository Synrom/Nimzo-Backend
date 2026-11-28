BEGIN;

-- Keep exclusions by username so they also apply to accounts imported later.
CREATE TABLE IF NOT EXISTS leaderboard_exclusions (
  username VARCHAR(250) PRIMARY KEY
);

CREATE OR REPLACE FUNCTION update_user_ranks()
RETURNS TRIGGER AS $$
BEGIN
  -- Wait for in-flight XP changes before applying an exclusion change.
  IF TG_TABLE_NAME = 'leaderboard_exclusions' THEN
    LOCK TABLE users IN SHARE ROW EXCLUSIVE MODE;
  END IF;

  WITH ranked AS (
    SELECT u.username,
           CASE WHEN e.username IS NULL THEN
             ROW_NUMBER() OVER (
               PARTITION BY (e.username IS NULL)
               ORDER BY u.xp DESC, u.username ASC
             )
           ELSE 0 END AS new_rank
    FROM users AS u
    LEFT JOIN leaderboard_exclusions AS e USING (username)
  )
  UPDATE users AS u
  SET rank = ranked.new_rank
  FROM ranked
  WHERE u.username = ranked.username
    AND u.rank <> ranked.new_rank;

  RETURN NULL;
END;
$$ LANGUAGE plpgsql;

DROP TRIGGER IF EXISTS trg_update_user_rank ON users;
CREATE TRIGGER trg_update_user_rank
AFTER INSERT OR UPDATE OF xp, username OR DELETE ON users
FOR EACH STATEMENT EXECUTE FUNCTION update_user_ranks();

DROP TRIGGER IF EXISTS trg_update_user_rank ON leaderboard_exclusions;
CREATE TRIGGER trg_update_user_rank
AFTER INSERT OR UPDATE OR DELETE ON leaderboard_exclusions
FOR EACH STATEMENT EXECUTE FUNCTION update_user_ranks();

-- The statement trigger also backfills ranks for existing users.
INSERT INTO leaderboard_exclusions (username)
VALUES ('Stockfish v17.1')
ON CONFLICT DO NOTHING;

CREATE INDEX IF NOT EXISTS users_leaderboard_rank_idx ON users (rank) WHERE rank > 0;

COMMIT;
