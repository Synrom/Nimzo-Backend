{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Models.NotificationDelivery where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import GHC.Generics (Generic)

-- | Everything one installation currently knows about its reminders: the ones
-- still planned, plus the recent ones that already became due.
data NotificationSnapshot = NotificationSnapshot
  { installationId :: Text
  , platform :: Text
  , appVersion :: Text
  , build :: Text
  , notifications :: [NotificationDelivery]
  } deriving (Eq, Show, Generic)
instance FromJSON NotificationSnapshot

data NotificationDelivery = NotificationDelivery
  { kind :: Text
  , surface :: Text
  , dueAt :: Int64
  , shown :: Bool
  , clickedAt :: Maybe Int64
  } deriving (Eq, Show, Generic)
instance FromJSON NotificationDelivery
instance ToJSON NotificationDelivery
