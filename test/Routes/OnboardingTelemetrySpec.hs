{-# LANGUAGE OverloadedStrings #-}
module Routes.OnboardingTelemetrySpec (spec) where
import Test.Hspec
import TestHelpers
import Routes.OnboardingTelemetry
import Data.Aeson
import Data.Either (isLeft)
import Database.PostgreSQL.Simple
import System.Environment (setEnv, unsetEnv)

spec :: Spec
spec = describe "OnboardingTelemetry" $ do
 it "fails closed for missing webhook secret" $ withCleanDb $ \conn -> do
  unsetEnv "REVENUECAT_WEBHOOK_SECRET"
  result <- runTestApp conn $ revenueCat Nothing (object [])
  result `shouldSatisfy` isLeft
 it "authenticates webhooks, drops private fields and deduplicates deliveries" $ withCleanDb $ \conn -> do
  _ <- execute_ conn "DELETE FROM onboarding_revenuecat_events"
  setEnv "REVENUECAT_WEBHOOK_SECRET" "test-only-secret-of-at-least-24-characters"
  let event = object ["event" .= object ["id" .= ("rc-id"::String),"type" .= ("INITIAL_PURCHASE"::String),"environment" .= ("SANDBOX"::String),"app_user_id" .= ("rc-user"::String),"subscriber_attributes" .= object ["email" .= ("private@example.org"::String), "nimzo_onboarding_session" .= object ["value" .= ("checkout-session"::String)]]]]
      auth = Just "Bearer test-only-secret-of-at-least-24-characters"
  _ <- runTestApp conn (revenueCat auth event) >>= expectRight
  _ <- runTestApp conn (revenueCat auth event) >>= expectRight
  rows <- query_ conn "SELECT payload ? 'subscriber_attributes' FROM onboarding_revenuecat_events" :: IO [Only Bool]
  rows `shouldBe` [Only False]
  query_ conn "SELECT payload->>'onboarding_session_id' FROM onboarding_revenuecat_events" `shouldReturn` [Only ("checkout-session"::String)]
  unsetEnv "REVENUECAT_WEBHOOK_SECRET"
 it "atomically validates interaction batches and deduplicates retries" $ withCleanDb $ \conn -> do
  let row = object ["session" .= ("session1"::String),"seq" .= (1::Int),"time" .= (1234::Int),
                    "visit" .= ("route-1"::String),"screen" .= ("OnboardingViewLine"::String),
                    "platform" .= ("ios"::String),"version" .= ("1.0"::String),"build" .= ("2"::String),
                    "kind" .= ("line_step"::String),"position" .= (4::Int),"control" .= ("next"::String),
                    "email" .= ("private@example.org"::String)]
      batch rows = object ["events" .= rows, "schema" .= (1::Int)]
  _ <- execute_ conn "DELETE FROM onboarding_interactions"
  result <- runTestApp conn $ interactions $ batch [row,Null]
  result `shouldSatisfy` isLeft
  query_ conn "SELECT count(*) FROM onboarding_interactions" `shouldReturn` [Only (0::Int)]
  _ <- runTestApp conn (interactions $ batch [row]) >>= expectRight
  _ <- runTestApp conn (interactions $ batch [row]) >>= expectRight
  query_ conn "SELECT seq,detail FROM onboarding_interactions" `shouldReturn` [(1::Int,object ["position" .= (4::Int),"control" .= ("next"::String)])]
