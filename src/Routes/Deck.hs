{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Routes.Deck where

import Data.Proxy
import Data.Maybe (fromMaybe)
import Servant (type (:<|>) (..), type (:>), ReqBody, JSON, QueryParam, Post, Get, Capture)
import Servant.Auth.Server (AuthResult(..), throwAll)
import App.AppM
import App.Error (throwAppError, AppError(..))
import App.Auth (AuthenticatedUser(..))
import Models.DeckDetails (DeckDetails(..))
import Models.DeckImage (DeckImageUploadRequest(..), DeckImageUploadResponse(..))
import Models.DeckPromotion (DeckPromotionRequest(..), DeckPromotionResponse(..))
import Models.DeckSearch (SearchContinuationsResponse, DeckSearchResult)
import Models.DeckRating (DeckRatingRequest(..))
import Models.Watermelon (JsonableMsg)
import Repo.Deck
import Models.Card (DeckContentQuery(..), PagedCards)
import qualified Routes.Watermelon as Watermelon

type API =
  "deck" :> "search" :> "full" :> QueryParam "query" String :> Get '[JSON] [DeckSearchResult]
  :<|> "deck" :> "search" :> "instant" :> QueryParam "query" String :> Get '[JSON] [DeckSearchResult]
  :<|> "deck" :> "feed" :> QueryParam "excludeAuthor" String :> Get '[JSON] [DeckSearchResult]
  :<|> "deck" :> "featured" :> QueryParam "source" String :> QueryParam "limit" Integer :> Get '[JSON] [DeckSearchResult]
  :<|> "deck" :> "search" :> "continuations" :> QueryParam "prefix" String :> QueryParam "color" String :> QueryParam "limitDecks" Integer :> QueryParam "limitContinuations" Integer :> Get '[JSON] SearchContinuationsResponse
  :<|> "deck" :> "cards" :> ReqBody '[JSON] DeckContentQuery :> Post '[JSON] PagedCards
  :<|> "deck" :> Capture "user_deck_id" String :> "continuations" :> QueryParam "prefix" String :> QueryParam "fen" String :> Get '[JSON] [String]

type SecureAPI =
  "deck" :> Capture "id" Integer :> Get '[JSON] DeckDetails
  :<|> "deck" :> Capture "id" Integer :> "rating" :> ReqBody '[JSON] DeckRatingRequest :> Post '[JSON] JsonableMsg
  :<|> "deck" :> Capture "id" Integer :> "image" :> ReqBody '[JSON] DeckImageUploadRequest :> Post '[JSON] DeckImageUploadResponse
  :<|> "deck" :> Capture "id" Integer :> "promotion" :> ReqBody '[JSON] DeckPromotionRequest :> Post '[JSON] DeckPromotionResponse
  :<|> "deck" :> "featured" :> Capture "id" Integer :> ReqBody '[JSON] DeckPromotionRequest :> Post '[JSON] DeckPromotionResponse
  :<|> "deck" :> Capture "id" Integer :> "promotion" :> "moderate" :> ReqBody '[JSON] DeckPromotionRequest :> Post '[JSON] DeckPromotionResponse

type Server =
  (Maybe String -> AppM [DeckSearchResult])
  :<|> (Maybe String -> AppM [DeckSearchResult])
  :<|> (Maybe String -> AppM [DeckSearchResult])
  :<|> (Maybe String -> Maybe Integer -> AppM [DeckSearchResult])
  :<|> (Maybe String -> Maybe String -> Maybe Integer -> Maybe Integer -> AppM SearchContinuationsResponse)
  :<|> (DeckContentQuery -> AppM PagedCards)
  :<|> (String -> Maybe String -> Maybe String -> AppM [String])

type SecureServer =
  (Integer -> AppM DeckDetails)
  :<|> (Integer -> DeckRatingRequest -> AppM JsonableMsg)
  :<|> (Integer -> DeckImageUploadRequest -> AppM DeckImageUploadResponse)
  :<|> (Integer -> DeckPromotionRequest -> AppM DeckPromotionResponse)
  :<|> (Integer -> DeckPromotionRequest -> AppM DeckPromotionResponse)
  :<|> (Integer -> DeckPromotionRequest -> AppM DeckPromotionResponse)

server :: Server
server =
  Repo.Deck.search
  :<|> Repo.Deck.searchInstant
  :<|> Repo.Deck.listFeed
  :<|> Repo.Deck.listFeatured
  :<|> (Repo.Deck.searchContinuations . fromMaybe "")
  :<|> listCardsHandler
  :<|> (\deckId mPrefix mFen -> Repo.Deck.listContinuations deckId mFen (fromMaybe "" mPrefix))

listCardsHandler :: DeckContentQuery -> AppM PagedCards
listCardsHandler query =
  Repo.Deck.listCardsOfDeck includeFenCards includeLikelihood query
  where
    schemaVersion = fromMaybe 3 query.schemaVersion
    includeFenCards = Watermelon.supportsCardFen schemaVersion
    includeLikelihood = Watermelon.supportsCardLikelihood schemaVersion

secureServer :: AuthResult AuthenticatedUser -> SecureServer
secureServer auth =
  (\deckId -> Repo.Deck.findWithRating (fmap (.username) authenticatedUser) deckId)
  :<|> ratingHandler
  :<|> imageUploadHandler
  :<|> promotionHandler
  :<|> promotionHandler
  :<|> moderationHandler
  where
    authenticatedUser :: Maybe AuthenticatedUser
    authenticatedUser = case auth of
      Authenticated user -> Just user
      _ -> Nothing

    ratingHandler :: Integer -> DeckRatingRequest -> AppM JsonableMsg
    ratingHandler = case authenticatedUser of
      Just user -> \deckId payload -> Repo.Deck.saveReview user.username deckId payload.rating payload.reviewText
      Nothing -> \_ _ -> throwAppError $ Unauthorized "No access."

    imageUploadHandler :: Integer -> DeckImageUploadRequest -> AppM DeckImageUploadResponse
    imageUploadHandler = case authenticatedUser of
      Just user -> \deckId payload -> Repo.Deck.saveDeckImage user.username deckId payload
      Nothing -> \_ _ -> throwAppError $ Unauthorized "No access."

    promotionHandler :: Integer -> DeckPromotionRequest -> AppM DeckPromotionResponse
    promotionHandler = case authenticatedUser of
      Just user -> \deckId payload -> Repo.Deck.savePromotion user.username deckId payload
      Nothing -> \_ _ -> throwAppError $ Unauthorized "No access."

    moderationHandler :: Integer -> DeckPromotionRequest -> AppM DeckPromotionResponse
    moderationHandler = case authenticatedUser of
      Just user -> \deckId payload -> Repo.Deck.savePromotionByModerator user.username deckId payload
      Nothing -> \_ _ -> throwAppError $ Unauthorized "No access."
