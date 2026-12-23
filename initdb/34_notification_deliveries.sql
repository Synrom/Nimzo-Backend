-- Additive: apply before the first mobile release that reports notifications.
-- One row per reminder on one app installation. Reminders are scheduled on the
-- device, so a row starts as a plan and counts as shown once due_at has passed.
-- That keeps people who never reopen the app in the denominator.
CREATE TABLE IF NOT EXISTS notification_deliveries (
  installation_id varchar(128) NOT NULL,
  kind varchar(64) NOT NULL,
  surface varchar(32) NOT NULL CHECK (surface IN ('notification', 'live_activity')),
  due_at timestamptz NOT NULL,
  -- The app reported this reminder as due, so later plans may not remove it.
  shown boolean NOT NULL,
  clicked_at timestamptz,
  platform varchar(16) NOT NULL,
  app_version varchar(64) NOT NULL,
  build varchar(64) NOT NULL,
  updated_at timestamptz NOT NULL DEFAULT now(),
  PRIMARY KEY (installation_id, kind, surface, due_at)
);

CREATE OR REPLACE VIEW notification_click_rates AS
SELECT
  kind,
  surface,
  platform,
  count(*) AS shown,
  count(clicked_at) AS clicked,
  round(100.0 * count(clicked_at) / count(*), 1) AS click_rate_percent
FROM notification_deliveries
WHERE shown OR due_at <= now()
GROUP BY kind, surface, platform;
