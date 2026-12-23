{-# LANGUAGE OverloadedStrings #-}

module Repo.ReelCashback where

import Database.PostgreSQL.Simple (Only (..), Query)
import Models.ReelCashback (ReelCashbackClaim)
import Repo.Classes
import Repo.Utils (one)

returnFields :: Query
returnFields = " id, reel_url, claimed_views, reward_percent, status, created_at "

insert :: MonadDB m => String -> String -> Integer -> Integer -> String -> m ReelCashbackClaim
insert username reelUrl viewCount percent paypalEmail =
  one =<< runQuery query (username, reelUrl, viewCount, percent, paypalEmail)
  where
    query :: Query
    query =
      "INSERT INTO reel_cashback_claims (username, reel_url, claimed_views, reward_percent, paypal_email) \
      \VALUES (?, ?, ?, ?, ?) RETURNING"
        <> returnFields

listByUsername :: MonadDB m => String -> m [ReelCashbackClaim]
listByUsername username = runQuery query (Only username)
  where
    query :: Query
    query =
      "SELECT"
        <> returnFields
        <> "FROM reel_cashback_claims WHERE username = ? ORDER BY id DESC"

-- | Whether someone else already claimed with this reel.
claimedByOther :: MonadDB m => String -> String -> m Bool
claimedByOther username reelUrl = do
  rows <- runQuery query (reelUrl, username)
  pure $ not $ null (rows :: [Only Integer])
  where
    query :: Query
    query =
      "SELECT id FROM reel_cashback_claims \
      \WHERE reel_url = ? AND username <> ? AND status <> 'rejected' LIMIT 1"
