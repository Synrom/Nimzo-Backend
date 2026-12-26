{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Routes.Learning (API, server, bootstrap, events, starter, parseEvent) where

import App.AppM (AppM)
import App.Error (AppError (BadRequest))
import Control.Monad (unless)
import Control.Monad.Except (throwError)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.Char (isAlphaNum, isAscii)
import Data.Int (Int32, Int64)
import qualified Data.Text as T
import Database.PostgreSQL.Simple (Only (..))
import Repo.Classes (execute, runQuery)
import Repo.Utils (one)
import Servant (JSON, Post, ReqBody, ServerT, type (:<|>) (..), type (:>))

type API = "learning" :>
    ( "bootstrap" :> ReqBody '[JSON] Value :> Post '[JSON] Value
    :<|> "events" :> ReqBody '[JSON] Value :> Post '[JSON] Value
    :<|> "starter" :> ReqBody '[JSON] Value :> Post '[JSON] Value
    )

server :: ServerT API AppM
server = bootstrap :<|> events :<|> starter

validate :: (Object -> Parser a) -> Value -> AppM a
validate parser = either (const $ throwError $ BadRequest "Invalid learning payload.") pure
  . parseEither (withObject "payload" parser)

identifier :: Int -> T.Text -> Parser T.Text
identifier n t = do
  unless (not (T.null t) && T.length t <= n &&
          T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("._:+-" :: String))) t)
    $ fail "Invalid identifier"
  pure t

platform :: T.Text -> Parser T.Text
platform os = if os `elem` ["ios","android"] then pure os else fail "Invalid platform"

arm :: T.Text -> Parser T.Text
arm v = if v `elem` ["A","B","C","D"] then pure v else fail "Invalid variant"

bootstrap :: Value -> AppM Value
bootstrap payload = do
  params <- validate (\o -> do
    iid <- o .: "install_id" >>= identifier 128
    sid <- o .: "session_id" >>= identifier 128
    os <- o .: "platform" >>= platform
    build <- o .: "build" >>= identifier 128
    eligible <- o .: "eligible" :: Parser Bool
    testing <- o .:? "test" .!= False
    forced <- o .:? "test_variant" >>= traverse arm
    unless (testing || forced == Nothing) $ fail "Test variant needs a test installation"
    pure (iid,sid,os,build,eligible,testing,forced)) payload
  Only result <- one =<< runQuery "SELECT learning_bootstrap(?,?,?,?,?,?,?)" params
  pure result

starter :: Value -> AppM Value
starter payload = do
  params <- validate (\o -> do
    iid <- o .: "install_id" >>= identifier 128
    requested <- o .:? "deck_id" :: Parser (Maybe Int32)
    unless (maybe True (>0) requested) $ fail "Invalid deck"
    pure (iid,requested)) payload
  Only result <- one =<< runQuery "SELECT learning_starter(?,?)" params
  maybe (throwError $ BadRequest "No available starter deck.") pure result

-- Accept new event names on old servers. Only small scalar details are allowed.
-- Never persist account data, game transcripts or raw interaction recordings.
parseEvent :: Value -> Parser Value
parseEvent = withObject "learning event" $ \o -> do
  eventId <- o .: "id" >>= identifier 128
  iid <- o .: "install_id" >>= identifier 128
  sid <- o .: "session_id" >>= identifier 128
  os <- o .: "platform" >>= platform
  build <- o .: "build" >>= identifier 128
  variant <- o .: "variant" >>= arm
  name <- o .: "name" >>= identifier 64
  time <- o .: "occurred_ms" :: Parser Int64
  unless (time > 0 && time < 32503680000000) $ fail "Invalid timestamp"
  detail <- o .:? "detail" .!= KM.empty
  unless (KM.size detail <= 24) $ fail "Too many detail fields"
  mapM_ check (KM.toList detail)
  pure $ object ["id" .= eventId, "install_id" .= iid, "session_id" .= sid,
    "platform" .= os, "build" .= build, "variant" .= variant, "name" .= name,
    "occurred_ms" .= time, "detail" .= detail]
  where
    check (key, val) = do
      field <- identifier 64 (Key.toText key)
      unless (T.toLower field `notElem` ["email","name","username","password","token","fen","pgn","moves","handle"])
        $ fail "Private detail"
      case val of
        Null -> pure ()
        Bool _ -> pure ()
        Number n | abs n <= 1e16 -> pure ()
        String s | T.length s <= 160 && not (T.any (== '\0') s) -> pure ()
        _ -> fail "Expected a bounded scalar"

events :: Value -> AppM Value
events payload = do
  rows <- validate (\o -> do
    batch <- o .: "events" :: Parser [Value]
    unless (not (null batch) && length batch <= 64) $ fail "Invalid batch size"
    mapM parseEvent batch) payload
  inserted <- execute
    "INSERT INTO learning_events(install_id,event_id,session_id,platform,build,variant,name,occurred_at,detail) \
    \SELECT e->>'install_id', e->>'id', e->>'session_id', e->>'platform', e->>'build', \
    \e->>'variant',e->>'name',to_timestamp((e->>'occurred_ms')::double precision/1000),e->'detail' \
    \FROM jsonb_array_elements(?::jsonb) e ON CONFLICT DO NOTHING" (Only $ encode rows)
  pure $ object ["accepted" .= True, "inserted" .= inserted]
