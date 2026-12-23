{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}

module Repo.User where

import Database.PostgreSQL.Simple (Only(..), Query)
import qualified Data.Text as T
import Control.Monad
import Data.List (foldl', sort)
import Data.Maybe (listToMaybe)
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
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
  | olduser.streak == 0 || elapsed > streakLossInterval =
      olduser {streak = 1, last_activity = now}
  | elapsed >= streakIncrementInterval =
      olduser {streak = olduser.streak + 1, last_activity = now}
  | otherwise =
      olduser {last_activity = now}
  where
    elapsed = diffUTCTime now olduser.last_activity
    streakIncrementInterval = 12 * 60 * 60
    streakLossInterval = 48 * 60 * 60

-- | Turns the review ages a client reports into points in time. Reviews from
-- the future count as now, and reviews older than 'maxReviewAge' are dropped.
reviewTimes :: UTCTime -> [Integer] -> [UTCTime]
reviewTimes now ages =
  [ addUTCTime (negate $ fromInteger $ max 0 age) now
  | age <- ages
  , age <= maxReviewAge
  ]
  where
    maxReviewAge = 30 * 24 * 60 * 60

-- | Replays reviews in the order they happened, so days studied offline each
-- count. Reviews up to 'last_activity' were already counted, which makes a
-- repeated push harmless. A zero streak has nothing counted yet.
applyReviews :: [UTCTime] -> User -> User
applyReviews reviews olduser = foldl' applyReview olduser (sort reviews)
  where
    applyReview user reviewedAt
      | user.streak > 0 && reviewedAt <= user.last_activity = user
      | otherwise = nextStreakStampAt reviewedAt user

updateXP :: Integer -> [UTCTime] -> User -> AppM User
updateXP nrCards reviews olduser = do
  let streakedUser = applyReviews reviews olduser
      finalUser = streakedUser { xp = olduser.xp + calcXp nrCards streakedUser.streak}
  one =<< runQuery query (finalUser.streak, finalUser.last_activity, finalUser.xp, olduser.username)
  where
    query :: Query
    query = "UPDATE users SET streak = ?, last_activity = ?, xp = ? WHERE username = ? RETURNING" <> returnFields

verify :: MonadDB m => String -> m ()
verify username = void $ execute "UPDATE users SET verified = TRUE WHERE username = ?" (Only username)
