{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeOperators #-}

module Routes.ReelCashback where

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Servant (Get, JSON, Post, ReqBody, type (:<|>) (..), type (:>))
import Servant.Auth.Server (AuthResult (..))
import App.AppM
import App.Async (forkAppM)
import App.Auth (AuthenticatedUser (..))
import App.Error (AppError (..), throwAppError)
import App.Mail (sendReelCashbackNotification)
import Models.ReelCashback
import Repo.Utils (ensure, orThrow)
import qualified Repo.ReelCashback as ReelCashbackRepo

type API =
  "reel-cashback" :> Get '[JSON] [ReelCashbackClaim]
  :<|> "reel-cashback" :> ReqBody '[JSON] ReelCashbackPayload :> Post '[JSON] ReelCashbackClaim

type Server =
  AppM [ReelCashbackClaim]
  :<|> (ReelCashbackPayload -> AppM ReelCashbackClaim)

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace

listClaims :: String -> AppM [ReelCashbackClaim]
listClaims = ReelCashbackRepo.listByUsername

saveClaim :: String -> ReelCashbackPayload -> AppM ReelCashbackClaim
saveClaim claimant payload = do
  let paypalEmail = trim payload.paypal_email
  reelUrl <- orThrow (BadRequest "Please enter a link to an Instagram or TikTok video.") $
    normalizeReelUrl (trim payload.reel_url)
  ensure (BadRequest "This link is too long.") (length reelUrl <= reelUrlMaxLength)
  ensure (BadRequest "Please enter a valid PayPal email address.") $
    looksLikeEmail paypalEmail && length paypalEmail <= paypalEmailMaxLength
  percent <- orThrow (BadRequest "Your reel needs at least 2,000 views.") $
    rewardPercent payload.views

  usedByOther <- ReelCashbackRepo.claimedByOther claimant reelUrl
  ensure (AlreadyExists "This reel was already used for a claim.") (not usedByOther)
  existing <- ReelCashbackRepo.listByUsername claimant
  let openPercents = [claim.reward_percent | claim <- existing, claim.status /= "rejected"]
  ensure (AlreadyExists "You already claimed this reward.") (all (< percent) openPercents)

  claim <- ReelCashbackRepo.insert claimant reelUrl payload.views percent paypalEmail
  forkAppM $ sendReelCashbackNotification claimant paypalEmail claim openPercents
  pure claim

server :: AuthResult AuthenticatedUser -> Server
server (Authenticated user) =
  listClaims user.username
  :<|> saveClaim user.username
server _ = throwAppError $ Unauthorized "No access."
