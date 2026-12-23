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
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wall -Wno-orphans #-}

module App.Server where

import Servant (Server, ServerT, hoistServerWithContext, type (:<|>) (..))
import Servant.Auth.Server
import Data.Proxy
import App.API
import App.AppM
import App.Env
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
import App.Auth (AuthenticatedUser)

secureServerT :: AuthResult AuthenticatedUser -> ServerT SecureAPI AppM
secureServerT auth = 
  Watermelon.server auth 
  :<|> User.server auth
  :<|> Onboarding.secureServer auth
  :<|> DeckRoutes.secureServer auth
  :<|> StreakNotification.server auth

serverT :: ServerT API AppM
serverT = secureServerT :<|> Onboarding.publicServer :<|> OnboardingTelemetry.server :<|> NotificationDelivery.server :<|> Experiment.server :<|> AndroidRoutes.server :<|> AuthRoutes.server :<|> DeckRoutes.server

mkServer :: Env -> Servant.Server API
mkServer env = hoistServerWithContext api (Proxy :: Proxy '[JWTSettings, CookieSettings]) (nt env) serverT
