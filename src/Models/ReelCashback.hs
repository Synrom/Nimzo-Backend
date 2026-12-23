{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Models.ReelCashback where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List (dropWhileEnd, isPrefixOf, isSuffixOf)
import Data.Time (UTCTime)
import Database.PostgreSQL.Simple (FromRow)
import GHC.Generics
import Network.URI (URI (..), URIAuth (..), parseURI)

data ReelCashbackPayload = ReelCashbackPayload
  { reel_url :: String,
    views :: Integer,
    paypal_email :: String
  }
  deriving (Eq, Show, Generic)

instance ToJSON ReelCashbackPayload
instance FromJSON ReelCashbackPayload

-- | What the claimant sees of their own claims.
data ReelCashbackClaim = ReelCashbackClaim
  { id :: Integer,
    reel_url :: String,
    claimed_views :: Integer,
    reward_percent :: Integer,
    status :: String,
    created_at :: UTCTime
  }
  deriving (Eq, Show, Generic)

instance ToJSON ReelCashbackClaim
instance FromJSON ReelCashbackClaim
instance FromRow ReelCashbackClaim

reelUrlMaxLength :: Int
reelUrlMaxLength = 500

paypalEmailMaxLength :: Int
paypalEmailMaxLength = 250

-- | Share of one subscription payment earned by a reel with this many views.
rewardPercent :: Integer -> Maybe Integer
rewardPercent viewCount
  | viewCount >= 20000 = Just 100
  | viewCount >= 2000 = Just 50
  | otherwise = Nothing

-- | Accepts Instagram and TikTok links only, and drops the query string and
-- fragment so that one reel shared twice is stored under one link.
normalizeReelUrl :: String -> Maybe String
normalizeReelUrl raw = do
  uri <- parseURI raw
  auth <- uriAuthority uri
  let host = map toLower (uriRegName auth)
      path = dropWhileEnd (== '/') (uriPath uri)
      isHost domain = host == domain || ('.' : domain) `isSuffixOf` host
      bareHost = if "www." `isPrefixOf` host then drop 4 host else host
  if uriScheme uri `elem` ["https:", "http:"]
    && null (uriUserInfo auth)
    && null (uriPort auth)
    && any isHost ["instagram.com", "tiktok.com"]
    && any isAlphaNum path
    then Just $ "https://" ++ bareHost ++ path
    else Nothing

looksLikeEmail :: String -> Bool
looksLikeEmail value = case break (== '@') value of
  (local, '@' : domain) ->
    not (null local)
      && '@' `notElem` domain
      && '.' `elem` drop 1 domain
      && last domain /= '.'
      && not (any isSpace value)
  _ -> False
