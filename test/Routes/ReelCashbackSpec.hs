{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Routes.ReelCashbackSpec (spec) where

import Data.List (isInfixOf)
import Database.PostgreSQL.Simple (Connection, execute_)
import Servant ((:<|>) (..))
import Servant.Auth.Server (AuthResult (..))
import Test.Hspec

import App.Auth (AuthenticatedUser)
import App.Error (AppError (..))
import Models.ReelCashback
import qualified Routes.Auth as AuthRoutes
import qualified Routes.ReelCashback as ReelCashbackRoutes
import TestHelpers

claim :: Connection -> String -> ReelCashbackPayload -> IO (Either AppError ReelCashbackClaim)
claim conn username = runTestApp conn . ReelCashbackRoutes.saveClaim username

withUsers :: (Connection -> IO a) -> IO a
withUsers action = withCleanDb $ \conn -> do
  _ <- runTestApp conn $ AuthRoutes.createUser $ mkTestUser "reel-user" "reel@example.com" "password"
  _ <- runTestApp conn $ AuthRoutes.createUser $ mkTestUser "other-user" "other@example.com" "password"
  action conn

reel :: String
reel = "https://www.instagram.com/reel/ABC123/?igsh=xyz"

shouldFailWith :: Show a => Either AppError a -> String -> Expectation
shouldFailWith result expected = do
  err <- expectLeft result
  case err of
    Internal message -> message `shouldSatisfy` (expected `isInfixOf`)
    _ -> expectationFailure $ "Expected Internal test wrapper error but got: " ++ show err

spec :: Spec
spec = describe "Routes.ReelCashback (secure)" $ do
  it "pays 50% from 2,000 views and 100% from 20,000" $
    map rewardPercent [1999, 2000, 19999, 20000] `shouldBe` [Nothing, Just 50, Just 50, Just 100]

  it "accepts only Instagram and TikTok links, without tracking parameters" $ do
    normalizeReelUrl reel `shouldBe` Just "https://instagram.com/reel/ABC123"
    normalizeReelUrl "https://vm.tiktok.com/ZM123/" `shouldBe` Just "https://vm.tiktok.com/ZM123"
    map normalizeReelUrl
      ["https://instagram.com/", "https://notinstagram.com/reel/A", "https://instagram.com.evil.com/a", "javascript:alert(1)", "hello"]
      `shouldBe` replicate 5 Nothing

  it "stores a pending claim that its owner can list" $ withUsers $ \conn -> do
    saved <- expectRight =<< claim conn "reel-user" (ReelCashbackPayload reel 2500 " pay@example.com ")
    saved.reward_percent `shouldBe` 50
    saved.status `shouldBe` "pending"
    saved.reel_url `shouldBe` "https://instagram.com/reel/ABC123"

    let listFor username = runTestApp conn $ ReelCashbackRoutes.listClaims username
    (expectRight =<< listFor "reel-user") >>= (`shouldBe` [saved])
    (expectRight =<< listFor "other-user") >>= (`shouldBe` [])

  it "rejects too few views and invalid PayPal addresses" $ withUsers $ \conn -> do
    tooFew <- claim conn "reel-user" (ReelCashbackPayload reel 1999 "pay@example.com")
    tooFew `shouldFailWith` "at least 2,000 views"
    badEmail <- claim conn "reel-user" (ReelCashbackPayload reel 2000 "not an email")
    badEmail `shouldFailWith` "valid PayPal email"

  it "allows moving up to 100% with the same reel, but not claiming a tier twice" $ withUsers $ \conn -> do
    _ <- expectRight =<< claim conn "reel-user" (ReelCashbackPayload reel 2000 "pay@example.com")
    again <- claim conn "reel-user" (ReelCashbackPayload reel 3000 "pay@example.com")
    again `shouldFailWith` "already claimed"
    upgraded <- expectRight =<< claim conn "reel-user" (ReelCashbackPayload reel 20000 "pay@example.com")
    upgraded.reward_percent `shouldBe` 100
    lower <- claim conn "reel-user" (ReelCashbackPayload reel 2000 "pay@example.com")
    lower `shouldFailWith` "already claimed"

  it "blocks a reel someone else used, and frees it once that claim is rejected" $ withUsers $ \conn -> do
    _ <- expectRight =<< claim conn "reel-user" (ReelCashbackPayload reel 2000 "pay@example.com")
    stolen <- claim conn "other-user" (ReelCashbackPayload "http://instagram.com/reel/ABC123" 2000 "me@example.com")
    stolen `shouldFailWith` "already used"
    _ <- execute_ conn "UPDATE reel_cashback_claims SET status = 'rejected'"
    _ <- expectRight =<< claim conn "other-user" (ReelCashbackPayload reel 2000 "me@example.com")
    _ <- expectRight =<< claim conn "reel-user" (ReelCashbackPayload "https://instagram.com/reel/OWN" 2000 "pay@example.com")
    pure ()

  it "denies unauthenticated users" $ withUsers $ \conn -> do
    let _ :<|> submit = ReelCashbackRoutes.server (Indefinite :: AuthResult AuthenticatedUser)
    result <- runTestApp conn $ submit (ReelCashbackPayload reel 2000 "pay@example.com")
    result `shouldFailWith` "No access."
