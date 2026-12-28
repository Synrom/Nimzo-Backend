{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Routes.Watermelon where

import Data.Proxy
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson (Value(..), object, (.=), toJSON)
import Data.Time.Clock
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds, getPOSIXTime)
import Servant (type (:<|>) (..), ServerError(..), err404, err401, type (:>), ReqBody, JSON, QueryParam, Post, Get, Patch, Capture)
import Servant.Auth.Server (AuthResult(..), throwAll)
import Control.Monad.Reader
import Control.Monad.Except
import Control.Monad
import App.AppM
import App.Env
import App.Error
import App.Auth (AuthenticatedUser(..))
import Models.Watermelon (PullParams(..), Migration(..), ChangesResponse(..), TableChanges(..), Changes(..), PushParams(..), Success(..))
import Repo.User as User
import Repo.UserCardView as UserCardView
import Repo.UserDeckView as UserDeckView
import Repo.Utils (ensureM, notNull, flattenChangeset, neitherM, neither, orThrow, arrayLength, getUTCNow, ensure, validateOrFailWith)
import Models.UserCardView
import Models.UserDeckView
import qualified Repo.Deck as Deck
import Models.Deck (Deck)
import Models.User (User(..))
import Repo.Xp (calcXp)

type API =
  "changes" :> "pull" :> ReqBody '[JSON] PullParams :> Post '[JSON] Value
  :<|> "changes" :> "push" :> ReqBody '[JSON] PushParams :> Post '[JSON] Success
  :<|> "learning" :> "complete" :> Capture "lesson" String :> ReqBody '[JSON] Integer :> Post '[JSON] Success

type Server =
  (PullParams -> AppM Value)
  :<|> (PushParams -> AppM Success)
  :<|> (String -> Integer -> AppM Success)

intToTime :: Integer -> UTCTime
intToTime = posixSecondsToUTCTime . fromIntegral

timeToInt :: UTCTime -> Integer
timeToInt = floor . utcTimeToPOSIXSeconds

mkChangesFor
  :: Monad m
  => (Maybe UTCTime -> m [a])
  -> (Maybe UTCTime -> m [a])
  -> (Maybe UTCTime -> m [String])
  -> Maybe UTCTime
  -> m (TableChanges a)
mkChangesFor created updated deleted t =
  TableChanges <$> created t <*> updated t <*> deleted t

mkTableChangesValue :: (a -> Value) -> TableChanges a -> Value
mkTableChangesValue rowToValue changes = object
  [ "created" .= map rowToValue changes.created
  , "updated" .= map rowToValue changes.updated
  , "deleted" .= changes.deleted
  ]

-- Watermelon schema versions:
-- v2 adds user_deck_views.color.
-- v3 adds user_deck_views study fields.
-- v4 adds user_card_views.fen; older clients neither receive fen-backed cards nor the fen field.
-- v5 adds user_card_views.likelihood.
supportsDeckColor :: Integer -> Bool
supportsDeckColor schemaVersion = schemaVersion >= 2

supportsDeckStudyFields :: Integer -> Bool
supportsDeckStudyFields schemaVersion = schemaVersion >= 3

supportsCardFen :: Integer -> Bool
supportsCardFen schemaVersion = schemaVersion >= 4

supportsCardLikelihood :: Integer -> Bool
supportsCardLikelihood schemaVersion = schemaVersion >= 5

deckViewForSchema :: Integer -> UserDeckView -> Value
deckViewForSchema schemaVersion
  | schemaVersion >= 6 = toJSON
  | supportsDeckStudyFields schemaVersion = \deck -> case toJSON deck of
      Object fields -> Object (KM.delete "catalog_deck_id" fields)
      other -> other
  | supportsDeckColor schemaVersion = schemaV2UserDeckView
  | otherwise = legacyUserDeckView

cardViewForSchema :: Integer -> UserCardView -> Value
cardViewForSchema schemaVersion
  | supportsCardLikelihood schemaVersion = schemaV5UserCardView
  | supportsCardFen schemaVersion = schemaV4UserCardView
  | otherwise = legacyUserCardView

cardChangesForSchema :: Integer -> TableChanges UserCardView -> TableChanges UserCardView
cardChangesForSchema schemaVersion changes
  | supportsCardFen schemaVersion = changes
  | otherwise = changes
      { created = filter ((== Nothing) . (.fen)) changes.created
      , updated = filter ((== Nothing) . (.fen)) changes.updated
      }

mkChangesForSchema :: Integer -> Changes -> Value
mkChangesForSchema schemaVersion changes = object
  [ "user_card_views" .= mkTableChangesValue (cardViewForSchema schemaVersion) (cardChangesForSchema schemaVersion changes.user_card_views)
  , "user_deck_views" .= mkTableChangesValue (deckViewForSchema schemaVersion) changes.user_deck_views
  ]

toPullPayload :: Integer -> ChangesResponse -> Value
toPullPayload schemaVersion response = object
  [ "changes" .= mkChangesForSchema schemaVersion response.changes
  , "timestamp" .= response.timestamp
  ]

pullRoute :: String -> PullParams -> AppM ChangesResponse
pullRoute username params = do
  now <- timeToInt <$> liftIO getCurrentTime
  let since = intToTime <$> params.lastPulledAt
  changesUdv <- mkChangesFor 
    (UserDeckView.createdSince username) 
    (UserDeckView.updatedSince username)
    (UserDeckView.deletedSince username) 
    since
  migratedDecks <- case (params.migration, since) of
    (Just migration, Just timestamp) | migration.from < 6 && params.schemaVersion >= 6 ->
      UserDeckView.unchangedCatalogCopies username timestamp
    _ -> pure []
  changesUcv <- mkChangesFor 
    (UserCardView.createdSince username)
    (UserCardView.updatedSince username)
    (UserCardView.deletedSince username)
    since
  pure $ ChangesResponse 
    { changes   = Changes
        { user_card_views = changesUcv
        , user_deck_views = changesUdv { updated = changesUdv.updated ++ migratedDecks }
        }
    , timestamp = now
    }

legacyUserDeckView :: UserDeckView -> Value
legacyUserDeckView deck = object
  [ "num_cards_today" .= deck.numCardsToday
  , "cards_per_day" .= deck.cardsPerDay
  , "num_cards_learnt" .= deck.numCardsLearnt
  , "is_author" .= deck.isAuthor
  , "user_id" .= deck.userId
  , "id" .= deck.udvId
  , "name" .= deck.name
  , "is_public" .= deck.isPublic
  , "description" .= deck.description
  , "num_cards_total" .= deck.numCardsTotal
  ]

schemaV2UserDeckView :: UserDeckView -> Value
schemaV2UserDeckView deck = object
  [ "num_cards_today" .= deck.numCardsToday
  , "cards_per_day" .= deck.cardsPerDay
  , "num_cards_learnt" .= deck.numCardsLearnt
  , "is_author" .= deck.isAuthor
  , "user_id" .= deck.userId
  , "id" .= deck.udvId
  , "name" .= deck.name
  , "is_public" .= deck.isPublic
  , "description" .= deck.description
  , "color" .= deck.color
  , "num_cards_total" .= deck.numCardsTotal
  ]

legacyUserCardView :: UserCardView -> Value
legacyUserCardView card = object
  [ "num_correct_trials" .= card.numCorrectTrials
  , "next_request_at" .= card.nextRequest
  , "user_id" .= card.userId
  , "user_deck_id" .= card.userDeckId
  , "id" .= card.ucvId
  , "moves" .= card.moves
  , "title" .= card.title
  , "color" .= card.color
  ]

schemaV4UserCardView :: UserCardView -> Value
schemaV4UserCardView card = object
  [ "num_correct_trials" .= card.numCorrectTrials
  , "next_request_at" .= card.nextRequest
  , "user_id" .= card.userId
  , "user_deck_id" .= card.userDeckId
  , "id" .= card.ucvId
  , "moves" .= card.moves
  , "title" .= card.title
  , "color" .= card.color
  , "fen" .= card.fen
  ]

schemaV5UserCardView :: UserCardView -> Value
schemaV5UserCardView card = object $
  [ "num_correct_trials" .= card.numCorrectTrials
  , "next_request_at" .= card.nextRequest
  , "user_id" .= card.userId
  , "user_deck_id" .= card.userDeckId
  , "id" .= card.ucvId
  , "moves" .= card.moves
  , "title" .= card.title
  , "color" .= card.color
  , "fen" .= card.fen
  ] ++ maybe [] (\likelihood -> ["likelihood" .= likelihood]) card.likelihood

pullRouteVersioned :: String -> PullParams -> AppM Value
pullRouteVersioned username params = do
  response <- pullRoute username params
  pure $ toPullPayload params.schemaVersion response

mergeError :: AppError
mergeError = MergeConflict "Modified objects after last pull."

unauthorized :: AppError
unauthorized = Unauthorized "You can only modify views of yourself."

recreatedDeletedDeckError :: AppError
recreatedDeletedDeckError = MergeConflict "Cannot recreate a deleted deck id."

infeasibleError :: AppError
infeasibleError = Unauthorized "Number of trials is infeasible."

invalidCardFen :: AppError
invalidCardFen = Unauthorized "Invalid card fen."

cardFenMaxLength :: Int
cardFenMaxLength = 92

validateCardFen :: [UserCardView] -> AppM ()
validateCardFen cards =
  ensure invalidCardFen $ all validFen cards
  where
    validFen card = maybe True ((<= cardFenMaxLength) . length) card.fen

validateOwnership :: AuthenticatedUser -> Changes -> AppM ()
validateOwnership user changes =
  if ownsAll user.username changes then pure ()
  else throwError unauthorized
  where
    allUCVs = flattenChangeset created updated (user_card_views changes)
    allUDVs = flattenChangeset created updated (user_deck_views changes)
    ownsAll who _ =
         all ((== who) . Models.UserCardView.userId) allUCVs
      && all ((== who) . Models.UserDeckView.userId) allUDVs

updateUser :: [UserCardView] -> String -> AppM User
updateUser cards username = do
  olduser <- orThrow unauthorized =<< User.findUsername username
  let active = not (null cards)
  if active 
    then do
      User.updateXP (arrayLength cards) olduser
    else do
      pure olduser

reportInfeasibleCardUpdated :: Integer -> UserCardView -> AppM ()
reportInfeasibleCardUpdated now proposalCard = do
  origCard <- UserCardView.find proposalCard.ucvId
  liftIO $ putStrLn "Infeasible card update:"
  liftIO $ putStrLn ("Old numCorrectTrials: " ++ show origCard.numCorrectTrials)
  liftIO $ putStrLn ("New numCorrectTrials: " ++ show proposalCard.numCorrectTrials)
  liftIO $ putStrLn ("Now: " ++ show now)
  liftIO $ putStrLn ("Old nextRequest: " ++ show origCard.nextRequest)
  liftIO $ putStrLn ("New nextRequest: " ++ show proposalCard.nextRequest)

reportInfeasibleCardCreated :: Integer -> Integer -> UserCardView -> AppM ()
reportInfeasibleCardCreated now lastPulledAt proposalCard = do
  liftIO $ putStrLn "Infeasible card created:"
  liftIO $ putStrLn ("numCorrectTrials: " ++ show proposalCard.numCorrectTrials)
  liftIO $ putStrLn ("Now: " ++ show now)
  liftIO $ putStrLn ("LastPulledAt: " ++ show lastPulledAt)
  liftIO $ putStrLn ("nextRequest: " ++ show proposalCard.nextRequest)



pushRoute :: AuthenticatedUser -> PushParams -> AppM Success
pushRoute user PushParams {lastPulledAt, changes} = do
  let since = intToTime lastPulledAt
  validateOwnership user changes
  recreatedDeletedDecks <- mapM (UserDeckView.wasDeleted user.username . (.udvId)) changes.user_deck_views.created
  ensure recreatedDeletedDeckError (not (or recreatedDeletedDecks))
  let ucvitems = flattenChangeset created updated (user_card_views changes)
      udvitems = flattenChangeset created updated (user_deck_views changes)
  validateCardFen ucvitems
  now <- liftIO getUTCNow
  validateOrFailWith infeasibleError (reportInfeasibleCardUpdated now) (UserCardView.infeasibleUpdated now) changes.user_card_views.updated
  validateOrFailWith infeasibleError (reportInfeasibleCardCreated now lastPulledAt) (pure . UserCardView.infeasibleCreated now lastPulledAt) changes.user_card_views.created
  ensureM mergeError $ neitherM [
    UserDeckView.modified user.username since udvitems,
    UserCardView.modified user.username since ucvitems ]
  User {xp, streak} <- updateUser changes.user_card_views.updated user.username
  mapM_ (UserDeckView.insertOrUpdate since) udvitems
  mapM_ (UserCardView.insertOrUpdate since) ucvitems
  mapM_ (UserCardView.delete user.username since) changes.user_card_views.deleted
  mapM_ (UserDeckView.delete user.username since) changes.user_deck_views.deleted
  -- TODO: do these as a background task
  mapM_ (Deck.insertOrUpdate . UserDeckView.userDeckToDeck) $ filter UserDeckView.authored udvitems
  pure $ Success xp streak "Synched successfully."

server :: AuthResult AuthenticatedUser -> Server
server (Authenticated user) = 
  pullRouteVersioned user.username
  :<|> pushRoute user
  :<|> completeLesson user.username
server _ = throwAppError $ Unauthorized "No access."

completeLesson :: String -> String -> Integer -> AppM Success
completeLesson username lessonId count = do
  ensure (BadRequest "Invalid lesson receipt.") (length lessonId <= 128 && not (null lessonId) && count >= 1 && count <= 6)
  ensureM (Unauthorized "Incremental lessons are unavailable.") $ User.canCreditLesson username
  let load = orThrow unauthorized =<< User.findUsername username
  old <- load
  credited <- User.creditLesson old lessonId count
  case credited of
    Just u -> pure $ Success u.xp u.streak "Lesson complete"
    Nothing -> do
      current <- load
      ensureM mergeError $ User.lessonCredited username lessonId
      pure $ Success current.xp current.streak "Already credited"
