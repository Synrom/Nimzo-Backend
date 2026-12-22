{-# LANGUAGE OverloadedStrings #-}

module Routes.NotificationDeliverySpec (spec) where

import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Text (Text)
import Database.PostgreSQL.Simple
import Test.Hspec

import Models.NotificationDelivery
import Routes.NotificationDelivery (server)
import TestHelpers

past, future :: Int64
past = 1700000000000
future = 4000000000000

planned, due, clicked :: Text -> Int64 -> NotificationDelivery
planned name time = NotificationDelivery name "notification" time False Nothing
due name time = NotificationDelivery name "notification" time True Nothing
clicked name time = NotificationDelivery name "notification" time True (Just $ time + 5000)

snapshot :: Text -> [NotificationDelivery] -> NotificationSnapshot
snapshot installation = NotificationSnapshot installation "ios" "1.0" "7"

rates :: Connection -> IO [(Text, Int64, Int64, Double)]
rates conn = query_ conn "SELECT kind,shown,clicked,click_rate_percent::float8 FROM notification_click_rates ORDER BY kind"

spec :: Spec
spec = describe "Notification deliveries" $ do
  let save conn value = runTestApp conn (server value) >>= expectRight

  it "replaces planned reminders and keeps shown ones" $ withCleanDb $ \conn -> do
    _ <- save conn $ snapshot "phone" [planned "daily-nudge" future, planned "excuse-me" future]
    _ <- save conn $ snapshot "phone" [due "daily-nudge" past, planned "excuse-me" (future + 1)]
    _ <- save conn $ snapshot "phone" []
    query_ conn "SELECT kind,shown FROM notification_deliveries" `shouldReturn` [("daily-nudge" :: Text, True)]

  it "leaves other installations alone" $ withCleanDb $ \conn -> do
    _ <- save conn $ snapshot "phone" [planned "daily-nudge" future]
    _ <- save conn $ snapshot "tablet" []
    query_ conn "SELECT count(*) FROM notification_deliveries" `shouldReturn` [Only (1 :: Int)]

  it "keeps the first click when a snapshot is repeated" $ withCleanDb $ \conn -> do
    _ <- save conn $ snapshot "phone" [clicked "daily-nudge" past, clicked "daily-nudge" past]
    _ <- save conn $ snapshot "phone" [(clicked "daily-nudge" past) { clickedAt = Just (past + 9000) }]
    _ <- save conn $ snapshot "phone" [due "daily-nudge" past]
    query_ conn "SELECT (extract(epoch FROM clicked_at-due_at))::int FROM notification_deliveries" `shouldReturn` [Only (5 :: Int)]

  it "counts passed reminders of people who never came back" $ withCleanDb $ \conn -> do
    _ <- save conn $ snapshot "clicker" [clicked "daily-nudge" past, planned "excuse-me" future]
    _ <- save conn $ snapshot "gone" [planned "daily-nudge" past]
    rates conn `shouldReturn` [("daily-nudge", 2, 1, 50)]

  it "rejects malformed snapshots" $ withCleanDb $ \conn -> do
    let rejected value = runTestApp conn (server value) >>= (`shouldSatisfy` isLeft)
    rejected $ snapshot "" []
    rejected $ (snapshot "phone" []) { platform = "web" }
    rejected $ snapshot "phone" [planned "bad kind" future]
    rejected $ snapshot "phone" [(planned "daily-nudge" future) { surface = "email" }]
    rejected $ snapshot "phone" [planned "daily-nudge" 0]
    rejected $ snapshot "phone" (replicate 101 $ planned "daily-nudge" future)
    query_ conn "SELECT count(*) FROM notification_deliveries" `shouldReturn` [Only (0 :: Int)]
