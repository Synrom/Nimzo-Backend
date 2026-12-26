{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}
module Routes.OnboardingTelemetry where

import App.AppM (AppM)
import App.Error (AppError(..))
import Control.Monad (unless, when)
import Data.Char (isAscii, isAlphaNum)
import Data.Int (Int64)
import qualified Data.Aeson.Key as Key
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Database.PostgreSQL.Simple (Only(..))
import Repo.Classes (execute)
import Servant hiding (Unauthorized)
import System.Environment (lookupEnv)

type API =
  "onboarding" :> "revenuecat" :> Header "Authorization" T.Text :> ReqBody '[JSON] Value :> Post '[JSON] Value

  :<|> "onboarding" :> "interactions" :> ReqBody '[JSON] Value :> Post '[JSON] Value

server :: ServerT API AppM
server = revenueCat :<|> interactions

boundedText :: Int -> Value -> Parser T.Text
boundedText limit = withText "bounded string" $ \s ->
  if T.null (T.strip s) || T.length s > limit then fail "Invalid string length" else pure s

parseOrReject :: Parser a -> AppM a
parseOrReject parser = either (const $ throwError $ BadRequest "Invalid onboarding payload.") pure (parseEither (const parser) Null)

revenueCat :: Maybe T.Text -> Value -> AppM Value
revenueCat authorization value = do
  secret <- liftIO $ lookupEnv "REVENUECAT_WEBHOOK_SECRET"
  unless (maybe False (\s -> length s >= 24 && authorization == Just ("Bearer " <> T.pack s)) secret) $
    throwError $ Unauthorized "Invalid webhook authorization."
  sanitized <- parseOrReject $ withObject "webhook" (\wrapper -> do
    event <- wrapper .: "event" :: Parser Object
    _ <- event .: "id" >>= boundedText 128
    eventType <- event .: "type" >>= boundedText 80
    environment <- event .: "environment" :: Parser T.Text
    unless (environment `elem` ["SANDBOX", "PRODUCTION"]) $ fail "Unknown billing environment"
    appUser <- event .:? "app_user_id" :: Parser (Maybe Value)
    if eventType == "TRANSFER" then pure () else unless (appUser /= Nothing) $ fail "Missing app user identity"
    mapM_ (boundedText 256) appUser
    mapM_ (\key -> do
      values <- event .:? key :: Parser (Maybe [Value])
      mapM_ (\ids -> do
        unless (length ids <= 100) $ fail "Too many aliases"
        mapM_ (boundedText 256) ids) values) ["aliases", "transferred_from", "transferred_to"]
    mapM_ (\key -> do
      text <- event .:? key :: Parser (Maybe Value)
      mapM_ (boundedText 256) text) ["original_app_user_id", "product_id", "transaction_id", "original_transaction_id", "period_type", "store", "currency", "cancel_reason", "expiration_reason"]
    mapM_ (\key -> do
      number <- event .:? key :: Parser (Maybe Double)
      unless (maybe True (\n -> not (isNaN n || isInfinite n) && abs n <= 1e16) number) $ fail "Invalid financial number")
      ["purchased_at_ms", "expiration_at_ms", "event_timestamp_ms", "price", "price_in_purchased_currency", "tax_percentage", "commission_percentage", "takehome_percentage"]
    let keys = ["id", "type", "app_user_id", "original_app_user_id", "aliases", "transferred_from", "transferred_to", "product_id", "transaction_id", "original_transaction_id", "period_type", "purchased_at_ms", "expiration_at_ms", "event_timestamp_ms", "environment", "store", "currency", "price", "price_in_purchased_currency", "tax_percentage", "commission_percentage", "takehome_percentage", "cancel_reason", "expiration_reason"]
        allowed = KM.filterWithKey (\key _ -> key `elem` keys) event
        attribute key = do
          Object attrs <- KM.lookup "subscriber_attributes" event
          Object attr <- KM.lookup key attrs
          String sid <- KM.lookup "value" attr
          if T.length sid <= 128 && not (T.null sid) && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("._:+-" :: String))) sid
            then Just sid else Nothing
        addAttr k target fields = maybe fields (\v -> KM.insert target (String v) fields) (attribute k)
        clean = Object $ addAttr "nimzo_install_id" "install_id"
                      $ addAttr "nimzo_onboarding_session" "onboarding_session_id" allowed
    unless (BL.length (encode clean) <= 32768) $ fail "Webhook exceeds limit"
    pure clean) value
  _ <- execute "INSERT INTO onboarding_revenuecat_events(event_id, payload) VALUES (?::jsonb->>'id', ?::jsonb) ON CONFLICT(event_id) DO NOTHING" (encode sanitized, encode sanitized)
  pure $ object ["accepted" .= True]

-- Decode the whole batch before the single atomic insert. Only named fields
-- reach the database, even if a future client accidentally sends route params.
interactions :: Value -> AppM Value
interactions body = do
  events <- parseOrReject $ withObject "batch" (\o -> do
    schema <- o .: "schema" :: Parser Int
    unless (schema == 1) $ fail "Unknown schema"
    items <- o .: "events" :: Parser [Value]
    unless (not (null items) && length items <= 24) $ fail "Invalid batch size"
    mapM interaction items) body
  _ <- execute "INSERT INTO onboarding_interactions(onboarding_session_id,seq,schema_version,occurred_ms,platform,app_version,build,screen,visit,kind,detail) SELECT e->>'session',(e->>'seq')::bigint,1,(e->>'time')::bigint,e->>'platform',e->>'version',e->>'build',e->>'screen',e->>'visit',e->>'kind',e->'detail' FROM jsonb_array_elements(?::jsonb) AS e ON CONFLICT (onboarding_session_id,seq) DO NOTHING" (Only $ encode events)
  pure $ object ["accepted" .= True]

interaction :: Value -> Parser Value
interaction = withObject "interaction" $ \o -> do
  let token key = do
        t <- o .: key >>= boundedText 128
        unless (T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("_-+." :: String))) t) $ fail "Invalid identifier"
        pure t
  session <- token "session"
  visit <- token "visit"
  screen <- token "screen"
  kind <- token "kind"
  platform <- token "platform"
  version <- token "version"
  build <- token "build"
  seqNo <- o .: "seq" :: Parser Int64
  time <- o .: "time" :: Parser Int64
  unless (seqNo > 0 && time > 0 && platform `elem` ["ios","android"]) $ fail "Invalid metadata"
  unless (kind `elem` ["screen","foreground","background","button","choice","learn_line_shown","line_step","engine_tap","move","move_rejected","coach_shown","coach_dismiss","scroll_end","permission","purchase","exit","touch_end","download","complete","board_position","flow_start","flow_resume","deck_line"]) $ fail "Unknown event"
  let keys = case kind of
        "screen" -> ["fromVisit","position","length","moves","fen","color"]
        "touch_end" -> ["x","y"]
        "button" -> ["control"]
        "choice" -> ["control","index"]
        "line_step" -> ["control","position"]
        "engine_tap" -> ["position"]
        "move" -> ["control","move"]
        "move_rejected" -> ["outcome","move"]
        "board_position" -> ["fen","position","color"]
        "scroll_end" -> ["control","index"]
        "deck_line" -> ["moves","fen","index"]
        "download" -> ["outcome","index"]
        "coach_shown" -> ["control"]
        "coach_dismiss" -> ["control"]
        "permission" -> ["outcome"]
        "purchase" -> ["outcome"]
        _ -> []
      detail = KM.filterWithKey (\k _ -> k `elem` keys) o
  when (kind == "line_step") $ do
    pos <- o .: "position" :: Parser Int
    direction <- o .: "control" :: Parser T.Text
    unless (pos >= 0 && direction `elem` ["next","prev"]) $ fail "Invalid line step"
  mapM_ (\key -> case KM.lookup key detail of
    Nothing -> pure ()
    Just v | key `elem` ["x","y","index","position","length"] -> do
               _ <- parseJSON v :: Parser Int
               pure ()
           | otherwise -> do
               let limit = if key == "moves" then 2048 else 128
               t <- boundedText limit v
               unless (T.all (\c -> isAscii c && (isAlphaNum c || c `elem` (" _./=+#:-" :: String))) t) $ fail ("Invalid " ++ Key.toString key)) keys
  pure $ object ["session" .= session,"visit" .= visit,"screen" .= screen,"kind" .= kind,
    "seq" .= seqNo,"time" .= time,"version" .= version,"build" .= build,"platform" .= platform,"detail" .= detail]
