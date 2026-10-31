{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Models.Onboarding where

import Data.Aeson (FromJSON, ToJSON)
import Database.PostgreSQL.Simple (FromRow)
import GHC.Generics

sessionIdMaxLength :: Int
sessionIdMaxLength = 128

lastStepMaxLength :: Int
lastStepMaxLength = 500

onboardingShortFieldMaxLength :: Int
onboardingShortFieldMaxLength = 50

motivationMaxLength :: Int
motivationMaxLength = 250

chessWeaknessMaxLength :: Int
chessWeaknessMaxLength = 250

knowsOpeningMaxLength :: Int
knowsOpeningMaxLength = 10

discoveryOpeningMaxLength :: Int
discoveryOpeningMaxLength = 250

data OnboardingPreferencesPayload = OnboardingPreferencesPayload
  { chess_level :: String,
    elo :: String,
    organization :: String,
    motivation :: String,
    study_goal :: String,
    chess_weakness :: Maybe String
  }
  deriving (Eq, Show, Generic)

instance ToJSON OnboardingPreferencesPayload
instance FromJSON OnboardingPreferencesPayload

data OnboardingPreferences = OnboardingPreferences
  { user_id :: String,
    chess_level :: String,
    elo :: String,
    organization :: String,
    motivation :: String,
    study_goal :: String,
    chess_weakness :: Maybe String
  }
  deriving (Eq, Show, Generic)

instance ToJSON OnboardingPreferences
instance FromJSON OnboardingPreferences
instance FromRow OnboardingPreferences

data AnonymousOnboardingProgressPayload = AnonymousOnboardingProgressPayload
  { onboarding_session_id :: String,
    last_step :: String,
    stopped :: Bool,
    chess_level :: Maybe String,
    elo :: Maybe String,
    organization :: Maybe String,
    motivation :: Maybe String,
    study_goal :: Maybe String,
    platform :: Maybe String,
    chess_weakness :: Maybe String,
    -- Whether the person said they already had an opening in mind
    -- ("yes"/"no") versus asking the discovery flow to choose for them.
    knows_opening :: Maybe String,
    -- The opening the discovery analysis flagged as the weak spot.
    discovery_opening :: Maybe String,
    -- The Elo-equivalent gain shown for fixing that opening.
    discovery_elo_gain :: Maybe Int,
    -- The deck id shown as the recommendation, whether or not downloaded.
    discovery_deck_id :: Maybe Int
  }
  deriving (Eq, Show, Generic)

instance ToJSON AnonymousOnboardingProgressPayload
instance FromJSON AnonymousOnboardingProgressPayload

data AnonymousOnboardingProgress = AnonymousOnboardingProgress
  { onboarding_session_id :: String,
    last_step :: String,
    stopped :: Bool,
    chess_level :: Maybe String,
    elo :: Maybe String,
    organization :: Maybe String,
    motivation :: Maybe String,
    study_goal :: Maybe String,
    platform :: Maybe String,
    chess_weakness :: Maybe String,
    knows_opening :: Maybe String,
    discovery_opening :: Maybe String,
    discovery_elo_gain :: Maybe Int,
    discovery_deck_id :: Maybe Int,
    claimed_by_user :: Maybe String
  }
  deriving (Eq, Show, Generic)

instance ToJSON AnonymousOnboardingProgress
instance FromJSON AnonymousOnboardingProgress
instance FromRow AnonymousOnboardingProgress

newtype ClaimAnonymousOnboardingPayload = ClaimAnonymousOnboardingPayload
  { onboarding_session_id :: String
  }
  deriving (Eq, Show, Generic)

instance ToJSON ClaimAnonymousOnboardingPayload
instance FromJSON ClaimAnonymousOnboardingPayload
