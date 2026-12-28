{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

module Repo.User where

import Database.PostgreSQL.Simple (Only(..), Query)
import Data.Aeson (Value)
import qualified Data.Text as T
import Control.Monad
import Control.Monad.IO.Class
import Data.Maybe (listToMaybe)
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Control.Exception (tryJust)
import Data.String (fromString)
import Repo.Classes
import Models.Deck (Deck(..))
import Repo.Utils (one)
import App.Error (AppError(..))
import Models.User (User(..), UserXP, UserEmail(..), UserID(..))
import Repo.Xp (calcXp)
import App.AppM (AppM)

returnFields :: Query
returnFields = " username, password, salt, premium, xp, streak, last_activity, rank, email, verified "

insert :: MonadDB m => User -> m User
insert user = one =<< runQuery query (user.username, user.password, user.salt, user.email)
  where
    query :: Query
    query = "INSERT INTO users (username, password, salt, email, xp) VALUES (?,?,?,?,10) RETURNING " <> returnFields

insertSocial :: MonadDB m => String -> T.Text -> T.Text -> String -> Bool -> m User
insertSocial username password salt email verified = one =<< runQuery query (username, password, salt, email, verified)
  where
    query :: Query
    query =
      "INSERT INTO users (username, password, salt, email, verified, xp) \
      \VALUES (?, ?, ?, ?, ?, 10) RETURNING "
      <> returnFields

changePwd :: MonadDB m => String -> T.Text -> T.Text -> m ()
changePwd username salt pwd = void $ execute "UPDATE users SET password = ?, salt = ? WHERE username = ?" (pwd, salt, username)

getUserID :: MonadDB m => UserEmail -> m UserID
getUserID (UEmail email) = one =<< runQuery query (Only email)
  where
    query :: Query
    query = "SELECT email, username, premium FROM users WHERE email = ?"

delete :: MonadDB m => String -> m ()
delete username = do
  -- delete all user cards
  execute "DELETE FROM user_card_views WHERE user_id = ?" (Only username)

  -- delete all decks
  execute "DELETE FROM decks WHERE author = ?" (Only username)

  -- delete all user decks
  execute "DELETE FROM user_deck_views WHERE user_id = ?" (Only username)

  -- delete all deleted_udvs
  execute "DELETE FROM deleted_udvs WHERE user_id = ?" (Only username)

  -- delete all deleted_ucvs
  execute "DELETE FROM deleted_ucvs WHERE user_id = ?" (Only username)

  -- delete user
  execute "DELETE FROM users WHERE username = ?" (Only username)
  return ()


find :: MonadDB m => String -> m (Maybe User)
find name = do
  listToMaybe <$> runQuery query (name, name)
  where
    query :: Query
    query = "SELECT" <> returnFields <> "FROM users WHERE username = ? OR email = ?"

findUsername :: MonadDB m => String -> m (Maybe User)
findUsername name = do
  listToMaybe <$> runQuery query (Only name)
  where
    query :: Query
    query = "SELECT" <> returnFields <> "FROM users WHERE username = ?"

findEmail :: MonadDB m => String -> m (Maybe User)
findEmail email = listToMaybe <$> runQuery query (Only email)
  where
    query :: Query
    query = "SELECT" <> returnFields <> "FROM users WHERE email = ?"

nextStreakStampAt :: UTCTime -> User -> User
nextStreakStampAt now olduser
  | olduser.streak == 0 =
      olduser {streak = 1, last_activity = now}
  | elapsed >= streakIncrementInterval =
      olduser {streak = olduser.streak + 1, last_activity = now}
  | otherwise =
      olduser {last_activity = now}
  where
    elapsed = diffUTCTime now olduser.last_activity
    streakIncrementInterval = 12 * 60 * 60

nextStreakStamp :: User -> IO User
nextStreakStamp olduser = do
  now <- getCurrentTime
  pure $ nextStreakStampAt now olduser

updateXP :: Integer -> User -> AppM User
updateXP nrCards olduser = do
  streakedUser <- liftIO $ nextStreakStamp olduser
  let finalUser = streakedUser { xp = olduser.xp + calcXp nrCards streakedUser.streak}
  one =<< runQuery query (finalUser.streak, finalUser.last_activity, finalUser.xp, olduser.username)
  where
    query :: Query
    query = "UPDATE users SET streak = ?, last_activity = ?, xp = ? WHERE username = ? RETURNING" <> returnFields

verify :: MonadDB m => String -> m ()
verify username = void $ execute "UPDATE users SET verified = TRUE WHERE username = ?" (Only username)

-- Ignore unassigned installs. Never attach a new device on a returning login.
attachLearning :: String -> Maybe String -> AppM ()
attachLearning username = mapM_ $ \iid -> void $ execute
  "UPDATE users SET learning_install_id = i.install_id FROM learning_installs i WHERE username = ? AND learning_install_id IS NULL AND i.install_id = ? AND i.enrolled"
  (username, iid)

accountLearning :: String -> AppM (Maybe String, Maybe Value)
accountLearning username = one =<< runQuery
  "SELECT i.install_id, CASE WHEN i.install_id IS NOT NULL THEN learning_bootstrap(i.install_id,i.session_id,i.platform,i.build,false,false,NULL) END FROM users u LEFT JOIN learning_installs i ON u.learning_install_id = i.install_id WHERE u.username = ?"
  (Only username)

-- The receipt and the award commit in the same statement. On a concurrent
-- account update, let the client retry against the new streak and XP.
creditLesson :: User -> String -> Integer -> AppM (Maybe User)
creditLesson old lessonId count = do
  stamped <- liftIO $ nextStreakStamp old
  let gain = calcXp count stamped.streak
  listToMaybe <$> runQuery
    ("WITH receipt AS (INSERT INTO lesson_completions(username, lesson_id) \
     \SELECT username, ? FROM users WHERE username = ? AND xp = ? AND last_activity = ? FOR UPDATE \
     \ON CONFLICT DO NOTHING RETURNING username) \
     \UPDATE users SET streak = ?, last_activity = ?, xp = xp + ? \
     \WHERE username IN (SELECT username FROM receipt) RETURNING" <> returnFields)
    (lessonId, old.username, old.xp, old.last_activity, stamped.streak, stamped.last_activity, gain)

lessonCredited :: String -> String -> AppM Bool
lessonCredited username lessonId = do
  Only found <- one =<< runQuery "SELECT EXISTS (SELECT 1 FROM lesson_completions WHERE username = ? AND lesson_id = ?)" (username, lessonId)
  pure found

canCreditLesson :: String -> AppM Bool
canCreditLesson username = do
  Only enabled <- one =<< runQuery
    "SELECT EXISTS (SELECT 1 FROM users u JOIN learning_installs i ON i.install_id = u.learning_install_id \
    \CROSS JOIN learning_config cfg WHERE u.username = ? AND i.enrolled \
    \AND (i.variant IN ('C','D') OR cfg.incremental_override IS TRUE))"
    (Only username)
  pure enabled
