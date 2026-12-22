{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Repo.UserSpec (spec) where

import Test.Hspec
import Data.Maybe (isJust, isNothing)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)

import TestHelpers
import Repo.User
import qualified Repo.Rank
import qualified Repo.UserIdentity
import Models.User hiding (PublicUser(..))
import Models.Rank (Direction(..), RankQuery(..))
import Models.UserIdentity (UserIdentity(..))
import App.Auth (hashWithSalt)

isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' _ = False

spec :: Spec
spec = describe "Repo.User" $ do

  describe "insert" $ do
    it "inserts a new user into the database" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "testuser" "test@example.com" "hashedpassword"
        result <- runTestApp conn $ Repo.User.insert user
        inserted <- expectRight result

        inserted.username `shouldBe` "testuser"
        inserted.email `shouldBe` "test@example.com"
        inserted.xp `shouldBe` 10
        inserted.streak `shouldBe` 0
        inserted.premium `shouldBe` False
        inserted.verified `shouldBe` False

    it "fails when inserting duplicate username" $ do
      withCleanDb $ \conn -> do
        let user1 = mkTestUser "testuser" "test1@example.com" "hashedpassword"
        let user2 = mkTestUser "testuser" "test2@example.com" "hashedpassword"

        _ <- runTestApp conn $ Repo.User.insert user1
        result <- runTestApp conn $ Repo.User.insert user2

        result `shouldSatisfy` isLeft'

    it "fails when inserting duplicate email" $ do
      withCleanDb $ \conn -> do
        let user1 = mkTestUser "user1" "same@example.com" "hashedpassword"
        let user2 = mkTestUser "user2" "same@example.com" "hashedpassword"

        _ <- runTestApp conn $ Repo.User.insert user1
        result <- runTestApp conn $ Repo.User.insert user2

        result `shouldSatisfy` isLeft'

  describe "find" $ do
    it "finds user by username" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "findme" "findme@example.com" "hashedpassword"
        _ <- runTestApp conn $ Repo.User.insert user

        result <- runTestApp conn $ Repo.User.find "findme"
        found <- expectRight result

        found `shouldSatisfy` isJust
        case found of
          Just u -> u.username `shouldBe` "findme"
          Nothing -> expectationFailure "Expected to find user"

    it "finds user by email" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "emailuser" "findemail@example.com" "hashedpassword"
        _ <- runTestApp conn $ Repo.User.insert user

        result <- runTestApp conn $ Repo.User.find "findemail@example.com"
        found <- expectRight result

        found `shouldSatisfy` isJust
        case found of
          Just u -> u.email `shouldBe` "findemail@example.com"
          Nothing -> expectationFailure "Expected to find user"

    it "returns Nothing for non-existent user" $ do
      withCleanDb $ \conn -> do
        result <- runTestApp conn $ Repo.User.find "nonexistent"
        found <- expectRight result
        found `shouldSatisfy` isNothing

  describe "findUsername" $ do
    it "finds user by username only" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "usernameonly" "email@example.com" "hashedpassword"
        _ <- runTestApp conn $ Repo.User.insert user

        result <- runTestApp conn $ Repo.User.findUsername "usernameonly"
        found <- expectRight result

        found `shouldSatisfy` isJust
        case found of
          Just u -> u.username `shouldBe` "usernameonly"
          Nothing -> expectationFailure "Expected to find user"

    it "returns Nothing when searching by email (username only search)" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "user1" "findbyemail@example.com" "hashedpassword"
        _ <- runTestApp conn $ Repo.User.insert user

        result <- runTestApp conn $ Repo.User.findUsername "findbyemail@example.com"
        found <- expectRight result

        found `shouldSatisfy` isNothing

  describe "account lifecycle" $ do
    it "looks up an email address and changes the password credentials" $ do
      withCleanDb $ \conn -> do
        _ <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "account-user" "account@example.com" "old-password")

        UID email username premium <- expectRight =<< runTestApp conn (Repo.User.getUserID $ UEmail "account@example.com")
        (email, username, premium) `shouldBe` ("account@example.com", "account-user", False)

        _ <- expectRight =<< runTestApp conn (Repo.User.changePwd "account-user" "replacement-salt" "replacement-hash")
        Just changed <- expectRight =<< runTestApp conn (Repo.User.findUsername "account-user")
        (changed.salt, changed.password) `shouldBe` ("replacement-salt", "replacement-hash")

    it "runs the repository deletion workflow and removes the user" $ do
      withCleanDb $ \conn -> do
        _ <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "delete-user" "delete@example.com" "password")
        _ <- expectRight =<< runTestApp conn (Repo.User.delete "delete-user")

        deleted <- expectRight =<< runTestApp conn (Repo.User.findUsername "delete-user")
        deleted `shouldBe` Nothing

  describe "rank and social identities" $ do
    it "excludes Stockfish and keeps the requested rank range contiguous after an XP update" $ do
      withCleanDb $ \conn -> do
        _ <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "rank-user-a" "rank-a@example.com" "password")
        _ <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "rank-user-b" "rank-b@example.com" "password")
        stockfish <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "Stockfish v17.1" "stockfish@example.com" "password")
        _ <- expectRight =<< runTestApp conn (Repo.User.updateXP 100 [] stockfish)

        ranked <- expectRight =<< runTestApp conn (Repo.Rank.listRank $ RankQuery 0 2 Down)
        ranked `shouldBe` [UserXP "rank-user-a" 10 1, UserXP "rank-user-b" 10 2]

        Just user <- expectRight =<< runTestApp conn (Repo.User.findUsername "rank-user-b")
        user.rank `shouldBe` 2

        _ <- expectRight =<< runTestApp conn (Repo.User.updateXP 1 [] user)
        first <- expectRight =<< runTestApp conn (Repo.Rank.listRank $ RankQuery 0 1 Down)
        first `shouldBe` [UserXP "rank-user-b" 20 1]

    it "finds and lists a stored provider identity" $ do
      withCleanDb $ \conn -> do
        _ <- expectRight =<< runTestApp conn (Repo.User.insert $ mkTestUser "identity-user" "identity@example.com" "password")
        let identity = UserIdentity "identity-user" "google" "subject-1" (Just "identity@example.com") True
        _ <- expectRight =<< runTestApp conn (Repo.UserIdentity.insertOrUpdate identity)

        found <- expectRight =<< runTestApp conn (Repo.UserIdentity.find "google" "subject-1")
        fmap (.username) found `shouldBe` Just "identity-user"
        listed <- expectRight =<< runTestApp conn (Repo.UserIdentity.listByUsername "identity-user")
        map (.providerSubject) listed `shouldBe` ["subject-1"]

  describe "updateXP" $ do
    it "updates user XP based on number of cards" $ do
      withCleanDb $ \conn -> do
        now <- getCurrentTime
        let user = mkTestUser "xpuser" "xp@example.com" "hashedpassword"
        inserted <- expectRight =<< runTestApp conn (Repo.User.insert user)

        result <- runTestApp conn $ Repo.User.updateXP 5 [now] inserted
        updated <- expectRight result

        updated.xp `shouldSatisfy` (> 0)
        updated.username `shouldBe` "xpuser"

    it "updates streak when appropriate" $ do
      withCleanDb $ \conn -> do
        now <- getCurrentTime
        let user = (mkTestUser "streakuser" "streak@example.com" "hashedpassword")
              { last_activity = now }
        inserted <- expectRight =<< runTestApp conn (Repo.User.insert user)

        -- Sleep briefly to ensure time has passed
        result <- runTestApp conn $ Repo.User.updateXP 3 [now] inserted
        updated <- expectRight result

        updated.streak `shouldBe` 1

  describe "nextStreakStampAt" $ do
    it "starts a zero streak at one" $ do
      let lastActivity = read "2026-07-29 08:00:00 UTC"
          now = read "2026-07-29 14:00:00 UTC"
          user = (mkTestUser "newstreak" "newstreak@example.com" "password")
            { Models.User.streak = 0
            , last_activity = lastActivity
            }

      (nextStreakStampAt now user).streak `shouldBe` 1

    it "increments after exactly 12 hours" $ do
      let lastActivity = read "2026-07-29 20:00:00 UTC"
          now = read "2026-07-30 08:00:00 UTC"
          user = (mkTestUser "nextday" "nextday@example.com" "password")
            { Models.User.streak = 4
            , last_activity = lastActivity
            }

      (nextStreakStampAt now user).streak `shouldBe` 5

    it "does not increment before 12 hours and records the latest review" $ do
      let lastActivity = read "2026-07-29 08:00:00 UTC"
          now = read "2026-07-29 19:59:59 UTC"
          user = (mkTestUser "sameday" "sameday@example.com" "password")
            { Models.User.streak = 4
            , last_activity = lastActivity
            }
          updated = nextStreakStampAt now user

      updated.streak `shouldBe` 4
      updated.last_activity `shouldBe` now

    it "increments when reviewing exactly 48 hours later" $ do
      let lastActivity = read "2026-07-27 08:00:00 UTC"
          now = read "2026-07-29 08:00:00 UTC"
          user = (mkTestUser "restartstreak" "restartstreak@example.com" "password")
            { Models.User.streak = 4
            , last_activity = lastActivity
            }

      (nextStreakStampAt now user).streak `shouldBe` 5

    it "still increments after more than 48 hours (deadline resets are handled elsewhere, e.g. a cron job)" $ do
      let lastActivity = read "2026-07-27 07:59:59 UTC"
          now = read "2026-07-29 08:00:00 UTC"
          user = (mkTestUser "expiredstreak" "expiredstreak@example.com" "password")
            { Models.User.streak = 4
            , last_activity = lastActivity
            }

      (nextStreakStampAt now user).streak `shouldBe` 5

    it "only increments by one no matter how many days have passed" $ do
      let lastActivity = read "2026-06-01 08:00:00 UTC"
          now = read "2026-07-29 08:00:00 UTC"
          user = (mkTestUser "longgap" "longgap@example.com" "password")
            { Models.User.streak = 4
            , last_activity = lastActivity
            }
          updated = nextStreakStampAt now user

      updated.streak `shouldBe` 5
      updated.last_activity `shouldBe` now

  describe "applyReviews" $ do
    let lastActivity = read "2026-07-20 08:00:00 UTC" :: UTCTime
        hoursLater hours = addUTCTime (hours * 60 * 60) lastActivity
        user = (mkTestUser "offline" "offline@example.com" "password")
          { Models.User.streak = 4
          , last_activity = lastActivity
          }

    it "counts every day studied offline, whatever order the reviews arrive in" $ do
      let updated = applyReviews (map hoursLater [72, 24, 48.1, 24.1, 48]) user

      updated.streak `shouldBe` 7
      updated.last_activity `shouldBe` hoursLater 72

    it "dates the streak by the review, not by the sync" $ do
      let updated = applyReviews [hoursLater 1] user

      updated.streak `shouldBe` 4
      updated.last_activity `shouldBe` hoursLater 1

    it "does not count the same reviews twice" $ do
      let reviews = map hoursLater [24, 48]
          once = applyReviews reviews user

      applyReviews reviews once `shouldBe` once

    it "ignores reviews from before the last counted activity" $ do
      applyReviews [hoursLater (-24)] user `shouldBe` user

    it "starts a zero streak from reviews made before the account existed" $ do
      let updated = applyReviews (map hoursLater [-26, -2]) user { Models.User.streak = 0 }

      updated.streak `shouldBe` 2
      updated.last_activity `shouldBe` hoursLater (-2)

  describe "reviewTimes" $ do
    it "clamps future reviews to now and drops implausibly old ones" $ do
      let now = read "2026-07-29 08:00:00 UTC"

      reviewTimes now [-3600, 60, 31 * 24 * 60 * 60] `shouldBe` [now, addUTCTime (-60) now]

  describe "password hashing" $ do
    it "hashes password with salt correctly" $ do
      let salt = "testsalt12345678"
      let password = "mypassword"
      let hash1 = hashWithSalt (T.pack salt) (T.pack password)
      let hash2 = hashWithSalt (T.pack salt) (T.pack password)

      hash1 `shouldBe` hash2
      hash1 `shouldNotBe` T.pack password

    it "produces different hashes for different salts" $ do
      let salt1 = "salt1234567890ab"
      let salt2 = "salt9876543210zy"
      let password = "samepassword"

      let hash1 = hashWithSalt (T.pack salt1) (T.pack password)
      let hash2 = hashWithSalt (T.pack salt2) (T.pack password)

      hash1 `shouldNotBe` hash2
