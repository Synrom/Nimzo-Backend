{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TestHelpers where

import Control.Exception (bracket, try, catch, SomeException)
import Control.Monad.Reader
import Control.Monad.Except
import Database.PostgreSQL.Simple
import Data.ByteString.Char8 (pack)
import qualified Data.ByteString.Lazy as LBS
import Data.Time (getCurrentTime, UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import System.Environment (lookupEnv)
import Data.String (fromString)
import Servant.Auth.Server
import Servant (ServerError(..), Handler, runHandler)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE

import App.Env
import App.AppM
import App.Error
import App.Config
import Models.User (User(..))
import Models.Deck (Deck(..))
import Models.UserDeckView (UserDeckView(..))
import Models.UserCardView (UserCardView(..))
import Models.Watermelon (PullParams (..))
import Models.StreakNotification (APNSEnvironment(Production))

-- | Test database connection string
-- Use a separate test database to avoid conflicts
testDbUrl :: IO String
testDbUrl = do
  maybeUrl <- lookupEnv "TEST_DATABASE_URL"
  case maybeUrl of
    Just url -> return url
    Nothing -> return "postgresql://postgres:postgres@localhost:5432/gambit_test"

-- | Create a test database connection
mkTestConn :: IO Connection
mkTestConn = do
  url <- testDbUrl
  conn <- connectPostgreSQL $ pack url
  -- Keep test output readable; schema bootstrap uses many IF EXISTS checks.
  _ <- execute_ conn "SET client_min_messages TO warning"
  pure conn

-- | Run an action with a test database connection that is cleaned up afterwards
withTestDb :: (Connection -> IO a) -> IO a
withTestDb = bracket mkTestConn close

-- | Clean all tables in the test database
cleanTestDb :: Connection -> IO ()
cleanTestDb conn = do
  _ <- execute_ conn "DELETE FROM notification_deliveries"
  _ <- execute_ conn "DELETE FROM notification_jobs"
  _ <- execute_ conn "DELETE FROM streak_live_activities"
  _ <- execute_ conn "DELETE FROM streak_notification_schedules"
  _ <- execute_ conn "DELETE FROM ios_notification_installations"
  _ <- execute_ conn "DELETE FROM android_emails"
  _ <- execute_ conn "DELETE FROM feedback"
  _ <- execute_ conn "DELETE FROM experiment_events"
  _ <- execute_ conn "DELETE FROM experiment_assignments"
  _ <- execute_ conn "DELETE FROM anonymous_onboarding_progress"
  _ <- execute_ conn "DELETE FROM user_onboarding_preferences"
  _ <- execute_ conn "DELETE FROM decks"
  _ <- execute_ conn "DELETE FROM user_card_views"
  _ <- execute_ conn "DELETE FROM deleted_ucvs"
  _ <- execute_ conn "DELETE FROM deleted_udvs"
  _ <- execute_ conn "DELETE FROM user_identities"
  _ <- execute_ conn "DELETE FROM user_deck_views"
  _ <- execute_ conn "DELETE FROM users"
  return ()

ensureTestSchema :: Connection -> IO ()
ensureTestSchema conn = do
  applySqlFile conn "initdb/30_leaderboard_exclusions.sql"
  applySqlFile conn "initdb/28_onboarding_telemetry.sql"
  applySqlFile conn "initdb/31_onboarding_interactions.sql"
  applySqlFile conn "initdb/23_streak_live_activity_notifications.sql"
  applySqlFile conn "initdb/24_locally_scheduled_live_activities.sql"
  applySqlFile conn "initdb/34_notification_deliveries.sql"
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS android_emails (\
    \ id SERIAL PRIMARY KEY,\
    \ email VARCHAR(250) NOT NULL,\
    \ created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP\
    \)"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS android_emails_email_idx ON android_emails(email)"
  applySqlFile conn "initdb/20_feedback.sql"
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS anonymous_onboarding_progress (\
    \ onboarding_session_id VARCHAR(128) PRIMARY KEY,\
    \ last_step VARCHAR(500) NOT NULL,\
    \ stopped BOOLEAN NOT NULL DEFAULT FALSE,\
    \ chess_level VARCHAR(50),\
    \ elo VARCHAR(50),\
    \ organization VARCHAR(50),\
    \ motivation VARCHAR(250),\
    \ study_goal VARCHAR(50),\
    \ platform VARCHAR(50),\
    \ heard_about_us VARCHAR(50),\
    \ claimed_by_user VARCHAR(250) UNIQUE REFERENCES users(username) ON DELETE SET NULL,\
    \ last_modified TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP,\
    \ created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP\
    \)"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS anonymous_onboarding_progress_last_step_idx ON anonymous_onboarding_progress(last_step)"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS anonymous_onboarding_progress_last_modified_idx ON anonymous_onboarding_progress(last_modified)"
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS user_onboarding_preferences (\
    \ user_id VARCHAR(250) PRIMARY KEY REFERENCES users(username) ON DELETE CASCADE,\
    \ chess_level VARCHAR(50) NOT NULL,\
    \ elo VARCHAR(50) NOT NULL,\
    \ organization VARCHAR(50) NOT NULL,\
    \ motivation VARCHAR(250) NOT NULL,\
    \ study_goal VARCHAR(50) NOT NULL,\
    \ heard_about_us VARCHAR(50) NOT NULL DEFAULT 'Other',\
    \ last_modified TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP,\
    \ created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP\
    \)"
  _ <- execute_ conn "ALTER TABLE user_onboarding_preferences ADD COLUMN IF NOT EXISTS heard_about_us VARCHAR(50) NOT NULL DEFAULT 'Other'"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS heard_about_us VARCHAR(50)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS platform VARCHAR(50)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ALTER COLUMN last_step TYPE VARCHAR(500)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS chess_weakness VARCHAR(250)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS knows_opening VARCHAR(10)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS discovery_opening VARCHAR(250)"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS discovery_elo_gain INTEGER"
  _ <- execute_ conn "ALTER TABLE anonymous_onboarding_progress ADD COLUMN IF NOT EXISTS discovery_deck_id INTEGER"
  applySqlFile conn "initdb/16_experiments.sql"
  _ <- execute_ conn "ALTER TABLE user_deck_views ADD COLUMN IF NOT EXISTS color VARCHAR(2)"
  _ <- execute_ conn "ALTER TABLE user_deck_views ADD COLUMN IF NOT EXISTS new_cards_today INTEGER NOT NULL DEFAULT 0"
  _ <- execute_ conn "ALTER TABLE user_deck_views ADD COLUMN IF NOT EXISTS last_study_date VARCHAR(10) NOT NULL DEFAULT ''"
  _ <- execute_ conn "ALTER TABLE user_card_views ADD COLUMN IF NOT EXISTS fen VARCHAR(92)"
  applySqlFile conn "initdb/22_user_card_view_likelihood.sql"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS color VARCHAR(2)"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS image_url VARCHAR(600)"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS featured_source VARCHAR(50)"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS featured_card_id VARCHAR(250)"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS featured_rank INTEGER"
  _ <- execute_ conn "ALTER TABLE decks ADD COLUMN IF NOT EXISTS video_url VARCHAR(1000)"
  applySqlFile conn "initdb/13_featured_deck_lines.sql"
  applySqlFile conn "initdb/14_featured_card_on_decks.sql"
  applySqlFile conn "initdb/07_deck_search_metadata.sql"
  applySqlFile conn "initdb/08_deck_search_metadata_functions_triggers.sql"
  applySqlFile conn "initdb/09_deck_search_metadata_backfill.sql"
  feedMigration <- readFile "initdb/32_library_feed.sql"
  _ <- execute_ conn (fromString $ T.unpack $ T.replace "CONCURRENTLY " "" $ T.pack feedMigration)
  applySqlFile conn "initdb/33_library_trial_starts.sql"
  applySqlFile conn "initdb/36_deck_starting_fen.sql"
  _ <- execute_ conn
    "ALTER TABLE decks \
    \ADD COLUMN IF NOT EXISTS search_vector tsvector \
    \GENERATED ALWAYS AS ( \
    \  setweight(to_tsvector('english', coalesce(name, '')), 'A') || \
    \  setweight(to_tsvector('english', coalesce(description, '')), 'B') \
    \) STORED"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS decks_search_vector_idx ON decks USING GIN (search_vector)"
  _ <- execute_ conn
    "ALTER TABLE decks \
    \ADD COLUMN IF NOT EXISTS search_vector_name tsvector \
    \GENERATED ALWAYS AS (to_tsvector('english', name)) STORED"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS decks_search_vector_name_idx ON decks USING GIN (search_vector_name)"
  -- The isolated test DB needs the same indexes, but execute_ sends the file
  -- as one transaction, where CREATE INDEX CONCURRENTLY is not allowed.
  searchMigration <- readFile "initdb/27_deck_search_relevance.sql"
  _ <- execute_ conn (fromString $ T.unpack $ T.replace "CONCURRENTLY " "" $ T.pack searchMigration)
  _ <- execute_ conn
    "CREATE TABLE IF NOT EXISTS user_identities (\
    \ id SERIAL PRIMARY KEY,\
    \ username VARCHAR(250) NOT NULL REFERENCES users(username) ON DELETE CASCADE,\
    \ provider VARCHAR(20) NOT NULL,\
    \ provider_subject VARCHAR(255) NOT NULL,\
    \ email VARCHAR(250),\
    \ email_verified BOOLEAN NOT NULL DEFAULT FALSE,\
    \ created_at TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP,\
    \ last_modified TIMESTAMP WITH TIME ZONE DEFAULT CURRENT_TIMESTAMP,\
    \ UNIQUE (provider, provider_subject)\
    \)"
  _ <- execute_ conn "CREATE INDEX IF NOT EXISTS user_identities_username_idx ON user_identities(username)"
  return ()

applySqlFile :: Connection -> FilePath -> IO ()
applySqlFile conn path = do
  sql <- readFile path
  _ <- execute_ conn (fromString sql)
  return ()

-- | Run a test with a clean database
withCleanDb :: (Connection -> IO a) -> IO a
withCleanDb action = withTestDb $ \conn -> do
  ensureTestSchema conn
  cleanTestDb conn
  action conn

-- | Create a test environment
mkTestEnv :: Connection -> IO Env
mkTestEnv conn = do
  jwtKey <- generateKey
  let jwtCfg = defaultJWTSettings jwtKey
  let mailCfg = Google "testuser" "testpass" "Test User" "test@example.com" "http://localhost/verify" "http://localhost/change" True
  let socialCfg = SocialAuthConfiguration ["test-google-client"] ["test-apple-client"]
  return $ Env conn jwtCfg mailCfg socialCfg "/tmp/nimzo-test-deck-images" "/deck-images" [] Nothing

-- | Streak delivery tests need configured push transport; no actual APNs calls
-- are made by the repository. Worker tests inject their transport separately.
runTestAppWithAPNS :: Connection -> AppM a -> IO (Either AppError a)
runTestAppWithAPNS conn action = do
  let cfg = APNSConfiguration "test-team" "test-key" "/tmp/test-apns-key.p8" "com.test.nimzo" Production
  env <- (\configured -> configured { apnsConfig = Just cfg }) <$> mkTestEnv conn
  result <- runHandler (nt env action)
  case result of
    Right val -> return $ Right val
    Left (e :: ServerError) -> return $ Left $ Internal $ TL.unpack $ TLE.decodeUtf8 $ errBody e

-- | Run an AppM action in a test environment
runTestApp :: Connection -> AppM a -> IO (Either AppError a)
runTestApp conn action = do
  env <- mkTestEnv conn
  -- Handler is IO (Either ServerError a)
  result <- runHandler (nt env action)
  case result of
    Right val -> return $ Right val
    Left (e :: ServerError) -> return $ Left $ Internal $ TL.unpack $ TLE.decodeUtf8 $ errBody e

-- | Helper to extract Right or fail the test
expectRight :: Show e => Either e a -> IO a
expectRight (Right a) = return a
expectRight (Left e) = error $ "Expected Right but got Left: " ++ show e

expectJust :: Maybe e -> IO e
expectJust (Just e) = return e
expectJust Nothing  = error "Expected Just bot got Nothing"

expectLeft :: Either e a -> IO e
expectLeft (Left e) = return e
expectLeft (Right _) = error "Expected Left but got Right"

-- | Create a test user
mkTestUser :: String -> String -> String -> User
mkTestUser uname email pwd = User
  { Models.User.username = uname
  , Models.User.password = T.pack pwd
  , Models.User.salt = "testsalt12345678"
  , Models.User.premium = False
  , Models.User.xp = 0
  , Models.User.streak = 0
  , Models.User.last_activity = read "2025-01-01 00:00:00 UTC"
  , Models.User.rank = 0
  , Models.User.email = email
  , Models.User.verified = False
  }

-- | Create a test deck
mkTestDeck :: Integer -> String -> String -> String -> Deck
mkTestDeck did dname author userDeckId = Deck
  { Models.Deck.deckId = did
  , Models.Deck.name = dname
  , Models.Deck.isPublic = True
  , Models.Deck.description = "Test deck description"
  , Models.Deck.color = Nothing
  , Models.Deck.numCardsTotal = 0
  , Models.Deck.author = author
  , Models.Deck.user_deck_id = userDeckId
  , Models.Deck.imageUrl = Nothing
  , Models.Deck.featuredSource = Nothing
  , Models.Deck.featuredCardId = Nothing
  , Models.Deck.featuredRank = Nothing
  , Models.Deck.videoUrl = Nothing
  }

-- | Create a test user deck view
mkTestUserDeckView :: String -> String -> String -> UserDeckView
mkTestUserDeckView viewId uid deckName = UserDeckView
  { Models.UserDeckView.catalogDeckId = Nothing
  , Models.UserDeckView.numCardsToday = 0
  , Models.UserDeckView.newCardsToday = 0
  , Models.UserDeckView.lastStudyDate = ""
  , Models.UserDeckView.cardsPerDay = 20
  , Models.UserDeckView.numCardsLearnt = 0
  , Models.UserDeckView.isAuthor = True
  , Models.UserDeckView.userId = uid
  , Models.UserDeckView.udvId = viewId
  , Models.UserDeckView.name = deckName
  , Models.UserDeckView.isPublic = True
  , Models.UserDeckView.description = "Test description"
  , Models.UserDeckView.color = Nothing
  , Models.UserDeckView.numCardsTotal = 0
  }

-- | Create a test user card view
mkTestUserCardView :: String -> String -> String -> String -> UserCardView
mkTestUserCardView cardId uid deckId mvs = UserCardView
  { Models.UserCardView.numCorrectTrials = 0
  , Models.UserCardView.nextRequest = 0
  , Models.UserCardView.userId = uid
  , Models.UserCardView.userDeckId = deckId
  , Models.UserCardView.ucvId = cardId
  , Models.UserCardView.moves = mvs
  , Models.UserCardView.title = "Test Card"
  , Models.UserCardView.color = "wh"
  , Models.UserCardView.fen = Nothing
  , Models.UserCardView.likelihood = Nothing
  }

mkTestPullParams :: UTCTime -> PullParams
mkTestPullParams time = PullParams (Just $ floor $ utcTimeToPOSIXSeconds time) 1 Nothing
