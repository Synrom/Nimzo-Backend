CREATE TABLE IF NOT EXISTS anonymous_onboarding_progress (
  onboarding_session_id VARCHAR(128) PRIMARY KEY,
  last_step VARCHAR(500) NOT NULL,
  stopped BOOLEAN NOT NULL DEFAULT FALSE,
  chess_level VARCHAR(50),
  elo VARCHAR(50),
  organization VARCHAR(50),
  motivation VARCHAR(250),
  study_goal VARCHAR(50),
  platform VARCHAR(50),
  heard_about_us VARCHAR(50),
  claimed_by_user VARCHAR(250) UNIQUE REFERENCES users(username) ON DELETE SET NULL,
  last_modified TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP,
  created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP
);

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS heard_about_us VARCHAR(50);

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS platform VARCHAR(50);

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS chess_weakness VARCHAR(250);

-- Widens a table created before this column was bumped to 500; a no-op once already widened.
ALTER TABLE anonymous_onboarding_progress
  ALTER COLUMN last_step TYPE VARCHAR(500);

CREATE INDEX IF NOT EXISTS anonymous_onboarding_progress_last_step_idx
  ON anonymous_onboarding_progress(last_step);

CREATE INDEX IF NOT EXISTS anonymous_onboarding_progress_last_modified_idx
  ON anonymous_onboarding_progress(last_modified);
