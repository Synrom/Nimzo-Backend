{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module Routes.NotificationDelivery where

import Servant (JSON, NoContent(..), ReqBody, ServerT, StdMethod(PUT), Verb, type (:>))
import App.AppM (AppM)
import Models.NotificationDelivery (NotificationSnapshot)
import Repo.NotificationDelivery (saveSnapshot)

-- | Public because the sale and trial reminders reach people without an
-- account. Rows are keyed by the app's random installation id.
type API =
  "notifications" :> "deliveries"
    :> ReqBody '[JSON] NotificationSnapshot
    :> Verb 'PUT 204 '[JSON] NoContent

server :: ServerT API AppM
server snapshot = saveSnapshot snapshot >> pure NoContent
