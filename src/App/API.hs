{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module App.API where

import Data.Proxy
import Servant
  ( Capture,
    Context (EmptyContext),
    Get,
    Handler,
    JSON,
    Patch,
    Post,
    QueryParam,
    ReqBody,
    Server,
    ServerError,
    err401,
    err404,
    err500,
    serveWithContext,
    throwError,
    type (:<|>) (..),
    type (:>),
  )
import Servant.Auth.Server
  ( AuthResult (Authenticated),
    FromJWT,
    JWTSettings,
    ToJWT,
    defaultCookieSettings,
    defaultJWTSettings,
    generateKey,
    makeJWT,
    throwAll,
    verifyJWT,
  )
import Servant.Server (Context ((:.)))
import Data.Text
import Servant.Foreign
import Servant.Auth (Auth, JWT)
import Models.User (User(..))
import Models.Deck (Deck(..))
import Models.UserDeckView (UserDeckView(..))
import Models.UserCardView (UserCardView(..))
import App.Auth (AuthenticatedUser(..), AuthRequest(..), AuthTokens(..), NewUser(..))
import qualified Routes.Deck as DeckRoutes
import qualified Routes.Auth as AuthRoutes
import qualified Routes.Android as AndroidRoutes
import qualified Routes.Watermelon as Watermelon
import qualified Routes.User as User
import qualified Routes.OnboardingTelemetry as OnboardingTelemetry
import qualified Routes.Onboarding as Onboarding
import qualified Routes.Experiment as Experiment
import qualified Routes.StreakNotification as StreakNotification
import qualified Routes.NotificationDelivery as NotificationDelivery

type SecureAPI =
  Watermelon.API
  :<|> User.API
  :<|> Onboarding.SecureAPI
  :<|> DeckRoutes.SecureAPI
  :<|> StreakNotification.API

type API =
  Auth '[JWT] AuthenticatedUser :> SecureAPI
    :<|> Onboarding.PublicAPI
    :<|> OnboardingTelemetry.API
    :<|> NotificationDelivery.API
    :<|> Experiment.API
    :<|> AndroidRoutes.API
    :<|> AuthRoutes.API
    :<|> DeckRoutes.API 

api :: Proxy API
api = Proxy
