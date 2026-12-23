-- Claims for the "post a reel, get your money back" offer. Payouts are sent by
-- hand over PayPal; see docs/reel-cashback.md for how to settle a claim.
CREATE TABLE IF NOT EXISTS reel_cashback_claims (
  id SERIAL PRIMARY KEY,
  username VARCHAR(250) NOT NULL REFERENCES users(username) ON DELETE CASCADE,
  reel_url VARCHAR(500) NOT NULL,
  claimed_views BIGINT NOT NULL,
  reward_percent INTEGER NOT NULL CHECK (reward_percent IN (50, 100)),
  paypal_email VARCHAR(250) NOT NULL,
  status VARCHAR(20) NOT NULL DEFAULT 'pending' CHECK (status IN ('pending', 'paid', 'rejected')),
  created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT CURRENT_TIMESTAMP
);

-- One claim per person and tier. A rejected claim can be submitted again.
CREATE UNIQUE INDEX IF NOT EXISTS reel_cashback_claims_open_tier_idx
  ON reel_cashback_claims(username, reward_percent)
  WHERE status <> 'rejected';
CREATE INDEX IF NOT EXISTS reel_cashback_claims_reel_url_idx ON reel_cashback_claims(reel_url);
