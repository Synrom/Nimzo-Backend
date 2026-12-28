{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DataKinds #-}

module Routes.AuthSpec (spec) where

import Test.Hspec
import Data.Aeson (eitherDecode)
import qualified Data.Text as T
import Data.Time (getCurrentTime, addUTCTime, secondsToNominalDiffTime)
import Control.Monad.IO.Class
import qualified Data.ByteString.Lazy.Char8 as LBS8
import Network.Wai (defaultRequest)
import Network.Wai.Internal (Request(..))
import Network.Wai.Test (runSession, srequest, SRequest(..), simpleStatus, simpleHeaders)
import Network.HTTP.Types.Status (status302, status400)
import Network.HTTP.Types.Header (hLocation)
import Servant (serveWithContext, Context (EmptyContext))
import Servant.Server (Context ((:.)))
import Servant.Auth.Server (defaultCookieSettings, JWTSettings, CookieSettings)

import TestHelpers
import Routes.Auth
import Routes.User
import qualified Routes.Onboarding as OnboardingRoutes
import Repo.User
import qualified Repo.UserIdentity as UserIdentity
import Models.User
import Models.SocialAuth
import Models.Onboarding
import Models.Watermelon (JsonableMsg(..))
import App.Auth
import Repo.Classes (MonadMail(mailCfg), execute)
import qualified App.Config as Config
import App.API (api)
import App.Server (mkServer)
import App.Env (Env(..))

isLeft' :: Either a b -> Bool
isLeft' (Left _) = True
isLeft' _ = False

spec :: Spec
spec = describe "Routes.Auth" $ do

  describe "account assignments" $ do
    it "attaches an enrolled install only on creation and restores it on login" $
      withCleanDb $ \conn -> do
        let create = mkTestUser "assigned" "assigned@example.com" "plainpassword"
        _ <- expectRight =<< runTestApp conn (execute
          "INSERT INTO learning_installs(install_id, session_id, platform, build, variant, enrolled, test, revision) VALUES ('test-arm-d','session','ios','1','D',true,true,1) ON CONFLICT DO NOTHING" ())
        created <- expectRight =<< runTestApp conn (createAccount (Just "test-arm-d") Nothing create)
        signedIn <- expectRight =<< runTestApp conn (authCheck (AuthRequest "assigned" "plainpassword"))
        signedIn.learningInstall `shouldBe` Just "test-arm-d"
        signedIn.learning `shouldBe` created.learning
        legacy <- expectRight =<< runTestApp conn (createUser (mkTestUser "legacy" "legacy@example.com" "plainpassword"))
        legacy.learningInstall `shouldBe` Nothing
        legacy.learning `shouldBe` Nothing

  describe "createUser" $ do
    it "creates a new user with hashed password" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "newuser" "newuser@example.com" "plainpassword"

        result <- runTestApp conn mailCfg
        mail_cfg <- expectRight result
        case mail_cfg of
          Config.Google _ _ _ _ _ _ isTest -> isTest `shouldBe` True

        result <- runTestApp conn $ Routes.Auth.createUser user
        newUserData <- expectRight result

        newUserData.username `shouldBe` "newuser"
        newUserData.email `shouldBe` "newuser@example.com"
        newUserData.xp `shouldBe` 10
        newUserData.verified `shouldBe` False

        -- Check that tokens were created
        newUserData.auth.access_token `shouldSatisfy` (not . null)
        newUserData.auth.refresh_token `shouldSatisfy` (not . null)

    it "stores the user with a hashed password, not plaintext" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "hashtest" "hash@example.com" "mypassword"

        _ <- runTestApp conn $ Routes.Auth.createUser user

        -- Fetch the user from database
        dbUserResult <- runTestApp conn $ Repo.User.find "hashtest"
        Just dbUser <- expectRight dbUserResult

        -- Password should not match plaintext
        Models.User.password dbUser `shouldNotBe` T.pack "mypassword"
        -- Password should be hashed
        T.length (Models.User.password dbUser) `shouldSatisfy` (> 20)

    it "fails when username already exists" $ do
      withCleanDb $ \conn -> do
        let user1 = mkTestUser "duplicate" "user1@example.com" "password1"
        let user2 = mkTestUser "duplicate" "user2@example.com" "password2"

        _ <- runTestApp conn $ Routes.Auth.createUser user1
        result <- runTestApp conn $ Routes.Auth.createUser user2

        result `shouldSatisfy` isLeft'

    it "fails when username is empty" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "" "empty-user@example.com" "password"
        result <- runTestApp conn $ Routes.Auth.createUser user
        result `shouldSatisfy` isLeft'

    it "fails when password is empty" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "empty-password-user" "empty-pwd@example.com" ""
        result <- runTestApp conn $ Routes.Auth.createUser user
        result `shouldSatisfy` isLeft'

    it "claims anonymous onboarding during signup when onboarding_session_id is provided" $ do
      withCleanDb $ \conn -> do
        let sessionId = "signup-claim-session-1"
        let anonPayload = AnonymousOnboardingProgressPayload sessionId "motivation" True (Just "beginner") (Just "0-800") (Just "Chess.com") (Just "Build a habit") (Just "0-5 mins") Nothing Nothing Nothing Nothing Nothing Nothing
        _ <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress anonPayload

        let user = mkTestUser "signup-claim-user" "signup-claim@example.com" "password"
        _ <- expectRight =<< runTestApp conn (Routes.Auth.createUserWithOnboarding (Just sessionId) user)

        progress <- expectRight =<< runTestApp conn (OnboardingRoutes.getAnonymousOnboardingProgress sessionId)
        progress.claimed_by_user `shouldBe` Just "signup-claim-user"

  describe "authCheck" $ do
    it "successfully authenticates with correct credentials" $ do
      withCleanDb $ \conn -> do
        -- Create a user first
        let password = "correctpassword"
        let user = mkTestUser "authuser" "auth@example.com" password
        _ <- runTestApp conn $ Routes.Auth.createUser user

        -- Try to authenticate
        let authReq = AuthRequest "authuser" password
        result <- runTestApp conn $ Routes.Auth.authCheck authReq
        authData <- expectRight result

        authData.username `shouldBe` "authuser"
        authData.auth.access_token `shouldSatisfy` (not . null)

    it "authenticates with email instead of username" $ do
      withCleanDb $ \conn -> do
        let password = "emailpassword"
        let user = mkTestUser "emailauth" "emailauth@example.com" password
        _ <- runTestApp conn $ Routes.Auth.createUser user

        let authReq = AuthRequest "emailauth@example.com" password
        result <- runTestApp conn $ Routes.Auth.authCheck authReq
        authData <- expectRight result

        authData.username `shouldBe` "emailauth"

    it "fails with incorrect password" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "wrongpass" "wrongpass@example.com" "correctpassword"
        _ <- runTestApp conn $ Routes.Auth.createUser user

        let authReq = AuthRequest "wrongpass" "wrongpassword"
        result <- runTestApp conn $ Routes.Auth.authCheck authReq

        result `shouldSatisfy` isLeft'

    it "fails with non-existent username" $ do
      withCleanDb $ \conn -> do
        let authReq = AuthRequest "nonexistent" "anypassword"
        result <- runTestApp conn $ Routes.Auth.authCheck authReq

        result `shouldSatisfy` isLeft'

  describe "refreshToken" $ do
    it "successfully refreshes access token with valid refresh token" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "refreshuser" "refresh@example.com" "password"
        result <- runTestApp conn $ do
          newUserData <- Routes.Auth.createUser user
          let refreshReq = AuthTokenRequest newUserData.auth.refresh_token
          tokens <- Routes.Auth.refreshToken refreshReq
          liftIO $ tokens.refresh_token `shouldBe` newUserData.auth.refresh_token
          return tokens

        tokens <- expectRight result
        tokens.access_token `shouldSatisfy` (not . null)

    it "fails with invalid refresh token" $ do
      withCleanDb $ \conn -> do
        let refreshReq = AuthTokenRequest "invalid.token.here"
        result <- runTestApp conn $ Routes.Auth.refreshToken refreshReq

        result `shouldSatisfy` isLeft'

  describe "completeSocialAuth" $ do
    it "creates a verified user and links a google identity on first login" $ do
      withCleanDb $ \conn -> do
        let profile = SocialProfile "google-sub-1" (Just "socialnew@example.com") True

        result <- runTestApp conn $ Routes.Auth.completeSocialAuth "google" profile (Just "socialnew") Nothing
        newUserData <- expectRight result

        newUserData.username `shouldBe` "socialnew"
        newUserData.email `shouldBe` "socialnew@example.com"
        newUserData.verified `shouldBe` True

        linkedUser <- expectRight =<< runTestApp conn (UserIdentity.findUser "google" "google-sub-1")
        fmap (.username) linkedUser `shouldBe` Just "socialnew"

    it "logs a social user into the same local account on repeated login" $ do
      withCleanDb $ \conn -> do
        let profile = SocialProfile "google-sub-repeat" (Just "repeat@example.com") True

        firstLogin <- expectRight =<< runTestApp conn (Routes.Auth.completeSocialAuth "google" profile (Just "repeatuser") Nothing)
        secondLogin <- expectRight =<< runTestApp conn (Routes.Auth.completeSocialAuth "google" profile Nothing Nothing)

        firstLogin.username `shouldBe` secondLogin.username
        secondLogin.email `shouldBe` "repeat@example.com"

    it "links a google identity to an existing local account with the same email" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "existinglocal" "existing@example.com" "password"
        _ <- runTestApp conn $ Routes.Auth.createUser user

        let profile = SocialProfile "google-sub-link" (Just "existing@example.com") True
        linkedLogin <- expectRight =<< runTestApp conn (Routes.Auth.completeSocialAuth "google" profile Nothing Nothing)

        linkedLogin.username `shouldBe` "existinglocal"

        linkedUser <- expectRight =<< runTestApp conn (UserIdentity.findUser "google" "google-sub-link")
        fmap (.username) linkedUser `shouldBe` Just "existinglocal"

    it "fails first-time social login when the provider supplies no email" $ do
      withCleanDb $ \conn -> do
        let profile = SocialProfile "apple-sub-no-email" Nothing False

        result <- runTestApp conn $ Routes.Auth.completeSocialAuth "apple" profile Nothing Nothing

        result `shouldSatisfy` isLeft'

    it "creates an unverified apple user from request email fallback when provider email is missing" $ do
      withCleanDb $ \conn -> do
        let profile = SocialProfile "apple-sub-fallback" Nothing False
        result <- runTestApp conn $ Routes.Auth.completeSocialAuth "apple" profile (Just "applefallback") (Just "applefallback@example.com")
        newUserData <- expectRight result

        newUserData.username `shouldBe` "applefallback"
        newUserData.email `shouldBe` "applefallback@example.com"
        newUserData.verified `shouldBe` False

  describe "anonymous onboarding progress" $ do
    it "decodes legacy anonymous onboarding progress JSON without platform" $ do
      let decoded =
            eitherDecode "{\"onboarding_session_id\":\"anon-session-legacy-json-1\",\"last_step\":\"elo\",\"stopped\":false}" ::
              Either String AnonymousOnboardingProgressPayload
      payload <- expectRight decoded
      payload.platform `shouldBe` Nothing

    it "decodes legacy anonymous onboarding progress JSON without chess_weakness" $ do
      let decoded =
            eitherDecode "{\"onboarding_session_id\":\"anon-session-legacy-json-2\",\"last_step\":\"elo\",\"stopped\":false}" ::
              Either String AnonymousOnboardingProgressPayload
      payload <- expectRight decoded
      payload.chess_weakness `shouldBe` Nothing

    it "stores and reads anonymous onboarding progress by session id" $ do
      withCleanDb $ \conn -> do
        let payload =
              AnonymousOnboardingProgressPayload
                "anon-session-read-1"
                "organization"
                True
                (Just "beginner")
                (Just "0-800")
                (Just "Lichess")
                Nothing
                Nothing
                (Just "ios")
                (Just "Openings")
                Nothing
                Nothing
                Nothing
                Nothing
        saveResult <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress payload
        Msg message <- expectRight saveResult
        message `shouldBe` "Successfully saved anonymous onboarding progress."

        progress <- expectRight =<< runTestApp conn (OnboardingRoutes.getAnonymousOnboardingProgress "anon-session-read-1")
        progress.onboarding_session_id `shouldBe` "anon-session-read-1"
        progress.last_step `shouldBe` "organization"
        progress.stopped `shouldBe` True
        progress.chess_level `shouldBe` Just "beginner"
        progress.elo `shouldBe` Just "0-800"
        progress.organization `shouldBe` Just "Lichess"
        progress.platform `shouldBe` Just "ios"
        progress.chess_weakness `shouldBe` Just "Openings"
        progress.claimed_by_user `shouldBe` Nothing

    it "accepts anonymous onboarding progress without platform for backwards compatibility" $ do
      withCleanDb $ \conn -> do
        let payload =
              AnonymousOnboardingProgressPayload
                "anon-session-backcompat-1"
                "elo"
                False
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
        saveResult <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress payload
        Msg message <- expectRight saveResult
        message `shouldBe` "Successfully saved anonymous onboarding progress."

        progress <- expectRight =<< runTestApp conn (OnboardingRoutes.getAnonymousOnboardingProgress "anon-session-backcompat-1")
        progress.platform `shouldBe` Nothing

    it "accepts anonymous onboarding progress without chess_weakness for backwards compatibility" $ do
      withCleanDb $ \conn -> do
        let payload =
              AnonymousOnboardingProgressPayload
                "anon-session-backcompat-2"
                "elo"
                False
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
        saveResult <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress payload
        Msg message <- expectRight saveResult
        message `shouldBe` "Successfully saved anonymous onboarding progress."

        progress <- expectRight =<< runTestApp conn (OnboardingRoutes.getAnonymousOnboardingProgress "anon-session-backcompat-2")
        progress.chess_weakness `shouldBe` Nothing

    it "rejects unsupported anonymous onboarding platforms" $ do
      withCleanDb $ \conn -> do
        let payload =
              AnonymousOnboardingProgressPayload
                "anon-session-platform-invalid-1"
                "elo"
                False
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                (Just "web")
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
        result <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress payload
        result `shouldSatisfy` isLeft'

    it "rejects anonymous onboarding chess_weakness longer than the max length" $ do
      withCleanDb $ \conn -> do
        let payload =
              AnonymousOnboardingProgressPayload
                "anon-session-weakness-too-long-1"
                "elo"
                False
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                (Just (replicate 251 'x'))
                Nothing
                Nothing
                Nothing
                Nothing
        result <- runTestApp conn $ OnboardingRoutes.saveAnonymousOnboardingProgress payload
        result `shouldSatisfy` isLeft'

  describe "apple auth endpoint shape" $ do
    it "exposes POST /auth/apple and expects SocialAuthRequest JSON" $ do
      withCleanDb $ \conn -> do
        env <- mkTestEnv conn
        let cookie = defaultCookieSettings
        let ctx :: Context '[JWTSettings, CookieSettings]
            ctx = jwtSettings env :. cookie :. EmptyContext
        let app = serveWithContext api ctx (mkServer env)
        let req = SRequest
              defaultRequest
                { requestMethod = "POST",
                  rawPathInfo = "/auth/apple",
                  pathInfo = ["auth", "apple"],
                  requestHeaders = [("Content-Type", "application/json")]
                }
              (LBS8.pack "{\"id_token\":123}")
        response <- runSession
          (srequest req)
          app

        -- Route exists; malformed request shape should fail with 400.
        simpleStatus response `shouldBe` status400

  describe "password hashing and salt generation" $ do
    it "generates different salts each time" $ do
      salt1 <- generateSalt
      salt2 <- generateSalt

      salt1 `shouldNotBe` salt2
      T.length salt1 `shouldBe` 16
      T.length salt2 `shouldBe` 16

    it "same password with different salts produces different hashes" $ do
      salt1 <- generateSalt
      salt2 <- generateSalt
      let password = T.pack "testpassword"

      let hash1 = hashWithSalt salt1 password
      let hash2 = hashWithSalt salt2 password

      hash1 `shouldNotBe` hash2

    it "same password with same salt produces same hash" $ do
      let salt = T.pack "fixedsalt1234567"
      let password = T.pack "testpassword"

      let hash1 = hashWithSalt salt password
      let hash2 = hashWithSalt salt password

      hash1 `shouldBe` hash2

  describe "apple callback" $ do
    let mkApp conn = do
          env <- mkTestEnv conn
          let ctx :: Context '[JWTSettings, CookieSettings]
              ctx = jwtSettings env :. defaultCookieSettings :. EmptyContext
          pure (serveWithContext api ctx (mkServer env))

    let mkCallbackReq body =
          SRequest
            defaultRequest
              { requestMethod = "POST"
              , rawPathInfo = "/apple/callback"
              , pathInfo = ["apple", "callback"]
              , requestHeaders = [("Content-Type", "application/x-www-form-urlencoded")]
              }
            (LBS8.pack body)

    it "redirects to chessanki:// deep link when state=mobile" $ do
      withCleanDb $ \conn -> do
        app <- mkApp conn
        response <- runSession (srequest $ mkCallbackReq "id_token=eyJ.test.tok&state=mobile") app
        simpleStatus response `shouldBe` status302
        lookup hLocation (simpleHeaders response) `shouldBe` Just "chessanki://auth/apple?id_token=eyJ.test.tok"

    it "redirects to web URL when state is not mobile" $ do
      withCleanDb $ \conn -> do
        app <- mkApp conn
        response <- runSession (srequest $ mkCallbackReq "id_token=eyJ.test.tok&state=web") app
        simpleStatus response `shouldBe` status302
        lookup hLocation (simpleHeaders response) `shouldBe` Just "https://nimzochess.com/?apple_token=eyJ.test.tok"

    it "redirects to web URL when state is absent" $ do
      withCleanDb $ \conn -> do
        app <- mkApp conn
        response <- runSession (srequest $ mkCallbackReq "id_token=eyJ.test.tok") app
        simpleStatus response `shouldBe` status302
        lookup hLocation (simpleHeaders response) `shouldBe` Just "https://nimzochess.com/?apple_token=eyJ.test.tok"

    it "falls back to web base URL when id_token is missing" $ do
      withCleanDb $ \conn -> do
        app <- mkApp conn
        response <- runSession (srequest $ mkCallbackReq "state=mobile") app
        simpleStatus response `shouldBe` status302
        lookup hLocation (simpleHeaders response) `shouldBe` Just "https://nimzochess.com/"

    it "correctly extracts id_token when Apple includes extra fields (code, user)" $ do
      withCleanDb $ \conn -> do
        app <- mkApp conn
        let body = "code=abc123&id_token=eyJ.test.tok&state=mobile&user=%7B%22name%22%3A%22John%22%7D"
        response <- runSession (srequest $ mkCallbackReq body) app
        simpleStatus response `shouldBe` status302
        lookup hLocation (simpleHeaders response) `shouldBe` Just "chessanki://auth/apple?id_token=eyJ.test.tok"

  describe "verify user" $ do
    it "checks that verifying a user works" $ do
      withCleanDb $ \conn -> do
        let user = mkTestUser "xpuser" "xp@example.com" "hashedpassword"

        newUserData <- expectRight =<< runTestApp conn (Routes.Auth.createUser user)
        userBeforeVerification <- expectRight =<< runTestApp conn (Routes.User.getUserRoute user.username)
        userBeforeVerification.verified `shouldBe` False

        result <- runTestApp conn $ do
          token <- createUserVerification user
          Routes.Auth.verifyUser $ Token token
        _ <- expectRight result

        userAfterVerification <- expectRight =<< runTestApp conn (Routes.User.getUserRoute user.username)
        userAfterVerification.verified `shouldBe` True
