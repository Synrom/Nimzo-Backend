{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Repo.NotificationDelivery (saveSnapshot) where

import Control.Monad (unless)
import Control.Monad.Except (throwError)
import Data.Aeson (encode)
import Data.Char (isAlphaNum, isAscii)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import App.Error (AppError(..))
import Models.NotificationDelivery
import Repo.Classes

-- | Replaces the installation's planned reminders and keeps every reminder that
-- was already shown. Repeating a snapshot changes nothing, and the first click
-- wins. This is one statement because requests share a database connection.
saveSnapshot :: MonadDB m => NotificationSnapshot -> m ()
saveSnapshot snapshot = do
  unless (validSnapshot snapshot) $ throwError $ BadRequest "Invalid notification snapshot."
  _ <- execute
    "WITH incoming AS (SELECT DISTINCT ON (e->>'kind',e->>'surface',e->>'dueAt') e->>'kind' AS kind,e->>'surface' AS surface,to_timestamp((e->>'dueAt')::bigint/1000.0) AS due_at,(e->>'shown')::boolean AS shown,to_timestamp((e->>'clickedAt')::bigint/1000.0) AS clicked_at FROM jsonb_array_elements(?::jsonb) AS e), \
    \removed AS (DELETE FROM notification_deliveries d WHERE d.installation_id=? AND NOT d.shown AND NOT EXISTS (SELECT 1 FROM incoming i WHERE i.kind=d.kind AND i.surface=d.surface AND i.due_at=d.due_at)) \
    \INSERT INTO notification_deliveries AS d (installation_id,kind,surface,due_at,shown,clicked_at,platform,app_version,build) SELECT ?,kind,surface,due_at,shown OR clicked_at IS NOT NULL,clicked_at,?,?,? FROM incoming \
    \ON CONFLICT (installation_id,kind,surface,due_at) DO UPDATE SET shown=d.shown OR EXCLUDED.shown,clicked_at=COALESCE(d.clicked_at,EXCLUDED.clicked_at),updated_at=now()"
    ( encode snapshot.notifications
    , snapshot.installationId
    , snapshot.installationId
    , snapshot.platform
    , snapshot.appVersion
    , snapshot.build
    )
  pure ()

validSnapshot :: NotificationSnapshot -> Bool
validSnapshot snapshot =
  validToken 128 snapshot.installationId
    && snapshot.platform `elem` ["ios", "android"]
    && validToken 64 snapshot.appVersion
    && validToken 64 snapshot.build
    && length snapshot.notifications <= 100
    && all validDelivery snapshot.notifications

validDelivery :: NotificationDelivery -> Bool
validDelivery delivery =
  validToken 64 delivery.kind
    && delivery.surface `elem` ["notification", "live_activity"]
    && validTime delivery.dueAt
    && maybe True validTime delivery.clickedAt

-- | The endpoint is public, so keep identifiers plain and bounded.
validToken :: Int -> Text -> Bool
validToken limit value =
  not (T.null value)
    && T.length value <= limit
    && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("_-+." :: String))) value

-- | Milliseconds since 1970, up to the year 2100.
validTime :: Int64 -> Bool
validTime time = time > 0 && time < 4102444800000
