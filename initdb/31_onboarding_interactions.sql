CREATE TABLE IF NOT EXISTS onboarding_interactions (
  onboarding_session_id varchar(128) NOT NULL,
  seq bigint NOT NULL CHECK (seq > 0),
  schema_version smallint NOT NULL,
  occurred_ms bigint NOT NULL,
  received_at timestamptz NOT NULL DEFAULT now(),
  platform text NOT NULL,
  app_version text NOT NULL,
  build text NOT NULL,
  screen text NOT NULL,
  visit text NOT NULL,
  kind text NOT NULL,
  detail jsonb NOT NULL,
  PRIMARY KEY (onboarding_session_id, seq)
);
