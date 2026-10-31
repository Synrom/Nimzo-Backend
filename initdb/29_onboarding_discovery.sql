-- Opening-discovery onboarding telemetry: whether the person already had an
-- opening in mind, and what the discovery flow actually showed them.
ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS knows_opening VARCHAR(10);

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS discovery_opening VARCHAR(250);

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS discovery_elo_gain INTEGER;

ALTER TABLE anonymous_onboarding_progress
  ADD COLUMN IF NOT EXISTS discovery_deck_id INTEGER;
