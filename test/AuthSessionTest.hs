{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Session regressions separate signed bearer validity from persisted ownership,
-- expiry and revocation. Cases use a freshly reset PostgreSQL-backed application.
module AuthSessionTest (authSessionTests) where

import APITest
import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Control.Monad (forM_, void, when)
import Data.Aeson (ToJSON, Value, eitherDecode, encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Char8 as B8
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isSpace, toLower)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (getCurrentTime)
import Data.UUID (UUID)
import Database.PostgreSQL.Simple (Only (..), execute_, query_)
import GHC.Generics (Generic)
import Jizhang.API.App (AppEnv (..))
import Jizhang.API.Types.Admin (AdminBootstrap (..))
import Jizhang.OIDC (AuthRuntime (..))
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Header (Header)
import Network.HTTP.Types.Status (status401, statusCode)
import Servant.Auth.Server (ToJWT, defaultJWTSettings, generateKey, makeJWT)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

-- | Deliberately omit session claims to exercise rejection of old UUID-only JWTs.
data LegacyClaims = LegacyClaims {authUserId :: UUID}
  deriving (Generic, ToJSON, ToJWT)

authSessionTests :: TestTree
authSessionTests =
  testGroup
    "Revocable application sessions"
    [ browserSessionTests,
      testCase "revoking one account's session leaves another session usable" $ withTestAppServer Nothing id $ \env _ _ conn -> do
        first <- setupUser env "alice"
        second <- setupUser env "bob"
        void $ runClient env (cGetMe $ mkTC first)
        void $ execute_ conn "UPDATE user_sessions SET revoked_at = now() WHERE user__id = (SELECT id FROM users WHERE username = 'alice')"
        runClientExpectStatus env status401 (cGetMe $ mkTC first)
        void $ runClient env (cGetMe $ mkTC second),
      testCase "correctly signed legacy UUID-only tokens cannot authorize application requests" $ do
        signingKey <- generateKey
        let settings = defaultJWTSettings signingKey
        withTestAppServer Nothing (\environment -> environment {appJWTSettings = settings}) $ \env _ _ conn -> do
          void $ setupUser env "alice"
          [Only identifier] <- query_ conn "SELECT id FROM users WHERE username = 'alice'"
          signed <- makeJWT (LegacyClaims identifier) settings Nothing
          case signed of
            Left _ -> assertFailure "Could not prepare legacy signed token"
            Right token -> runClientExpectStatus env status401 (cGetMe $ mkTC $ decodeUtf8 $ LBS.toStrict token),
      testCase "disabled users cannot use existing sessions or obtain a new password session" $ withTestAppServer Nothing id $ \env port manager conn -> do
        token <- setupUser env "alice"
        void $ execute_ conn "UPDATE users SET enabled = false WHERE username = 'alice'"
        runClientExpectStatus env status401 (cGetMe $ mkTC token)
        response <- postJson manager port "/auth/login" $ object ["loginIdentifier" .= ("alice" :: Text), "loginPassword" .= ("password123" :: Text)]
        assertEqual "disabled login" 401 (statusCode $ HTTP.responseStatus response),
      testCase "expired session fails even while its signed bearer token remains unexpired" $ withTestAppServer Nothing id $ \env _ _ conn -> do
        token <- setupUser env "alice"
        void $ execute_ conn "UPDATE user_sessions SET created_at = now() - interval '2 days', authenticated_at = now() - interval '2 days', expires_at = now() - interval '1 day'"
        runClientExpectStatus env status401 (cGetMe $ mkTC token),
      testCase "session cannot authorize a different user after its stored owner changes" $ withTestAppServer Nothing id $ \env _ _ conn -> do
        aliceToken <- setupUser env "alice"
        void $ setupUser env "bob"
        void $ execute_ conn "UPDATE user_sessions SET user__id = (SELECT id FROM users WHERE username = 'bob') WHERE user__id = (SELECT id FROM users WHERE username = 'alice')"
        runClientExpectStatus env status401 (cGetMe $ mkTC aliceToken),
      testCase "registration switch prevents signup without disabling existing local login" $ withTestAppServer Nothing id $ \env port manager conn -> do
        void $ setupUser env "alice"
        void $ execute_ conn "UPDATE auth_settings SET local_registration_enabled = false, revision = revision + 1"
        refused <-
          postJson manager port "/auth/register" $
            object
              ["registerUsername" .= ("bob" :: Text), "registerDisplayName" .= ("Bob" :: Text), "registerEmail" .= ("bob@example.test" :: Text), "registerPassword" .= ("password123" :: Text)]
        assertEqual "signup disabled" 403 (statusCode $ HTTP.responseStatus refused)
        response <- postJson manager port "/auth/login" $ object ["loginIdentifier" .= ("alice" :: Text), "loginPassword" .= ("password123" :: Text)]
        assertEqual "local login remains available" 200 (statusCode $ HTTP.responseStatus response),
      testCase "credential invalidation after password verification prevents session issuance" $ do
        armed <- newIORef False
        verified <- newEmptyMVar
        release <- newEmptyMVar
        finished <- newEmptyMVar
        -- The clock call is a post-password-verification barrier, not simulated time.
        -- It lets invalidation commit before the pending login can issue a session.
        let clock = do
              pause <- readIORef armed
              when pause $ putMVar verified () >> takeMVar release
              getCurrentTime
            configure environment = environment {appAuthRuntime = (appAuthRuntime environment) {authClock = clock}}
        withTestAppServer Nothing configure $ \env port manager conn -> do
          void $ setupUser env "alice"
          before <- query_ conn "SELECT count(*) FROM user_sessions" :: IO [Only Int]
          writeIORef armed True
          let oldLogin = postJson manager port "/auth/login" $ object ["loginIdentifier" .= ("alice" :: Text), "loginPassword" .= ("password123" :: Text)]
          bracket (forkFinally oldLogin $ putMVar finished) killThread $ \_ -> do
            ready <- timeout 10000000 (takeMVar verified)
            assertEqual "login reached post-verification clock barrier" (Just ()) ready
            void $ execute_ conn "UPDATE users SET password_hash = NULL, auth_invalidated_at = now() WHERE username = 'alice'"
            writeIORef armed False
            putMVar release ()
            outcome <- timeout 10000000 (takeMVar finished)
            case outcome of
              Just (Right response) -> assertEqual "stale proof rejected" 409 (statusCode $ HTTP.responseStatus response)
              _ -> assertFailure "Verified login did not finish safely"
            after <- query_ conn "SELECT count(*) FROM user_sessions" :: IO [Only Int]
            assertEqual "no session committed from stale proof" before after
    ]

-- | Keep redirects disabled so login status reflects the application response.
postJson :: HTTP.Manager -> Int -> String -> Value -> IO (HTTP.Response LBS.ByteString)
postJson manager port path value = do
  request <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> path)
  HTTP.httpLbs
    request
      { HTTP.method = "POST",
        HTTP.requestHeaders = [("Content-Type", "application/json")],
        HTTP.requestBody = HTTP.RequestBodyLBS (encode value),
        HTTP.redirectCount = 0
      }
    manager

browserSessionTests :: TestTree
browserSessionTests =
  testGroup
    "Same-origin browser sessions"
    [ testCase "establishment requires a live application bearer and exact browser metadata" $ withTestAppServer Nothing id $ \env port manager conn -> do
        token <- setupUser env "alice"
        let bearer = ("Authorization", "Bearer " <> encodeUtf8 token)
            establish headers = browserRequest manager port "POST" "/auth/session" headers Nothing
        forM_
          [ [],
            [bearer],
            [bearer, ("Origin", "https://app.example"), ("X-Jizhang-CSRF", "establish")],
            [bearer, ("Sec-Fetch-Site", "same-site"), ("X-Jizhang-CSRF", "establish")],
            [bearer, ("Sec-Fetch-Site", "cross-site"), ("X-Jizhang-CSRF", "establish")],
            [bearer, ("Sec-Fetch-Site", "same-origin"), ("X-Jizhang-CSRF", "restore")],
            [bearer, ("Sec-Fetch-Site", "same-origin"), ("Sec-Fetch-Site", "cross-site"), ("X-Jizhang-CSRF", "establish")]
          ]
          $ \headers -> do
            response <- establish headers
            assertRejected response
            assertNoSecrets [encodeUtf8 token] response
            assertEqual "rejection issues no cookie" [] (setCookies response)
        void $ execute_ conn "UPDATE user_sessions SET revoked_at = now()"
        establish (bearer : browserHeaders "establish") >>= expectHttp 401,
      testCase "cookie restores independently, is not a bearer, and cannot mint another cookie" $ withTestAppServer Nothing id $ \env port manager _ -> do
        token <- setupUser env "alice"
        (cookie, csrf, receipt) <- establishBrowser manager port token
        let value = B8.drop 1 $ B8.dropWhile (/= '=') cookie
        assertBool "cookie credential differs from application bearer" (value /= encodeUtf8 token)
        assertNoSecrets [encodeUtf8 token, value] receipt
        restored <- browserRequest manager port "GET" "/auth/session" (("Cookie", cookie) : browserHeaders "restore") Nothing
        expectHttp 200 restored
        assertNoStore restored
        assertEqual "restore retains session proof and user" (HTTP.responseBody receipt) (HTTP.responseBody restored)
        assertEqual "restore does not rotate browser cookie" [] (setCookies restored)
        browserRequest manager port "GET" "/auth/session" (browserHeaders "restore") Nothing >>= expectHttp 401
        browserRequest manager port "GET" "/users/me" [("Authorization", "Bearer " <> value)] Nothing >>= expectHttp 401
        browserRequest manager port "POST" "/auth/session" (("Cookie", cookie) : browserHeaders "establish") Nothing >>= assertRejected
        browserRequest manager port "POST" "/auth/session" (("Authorization", "Bearer " <> value) : browserHeaders "establish") Nothing >>= assertRejected
        browserRequest manager port "GET" "/users/me" (("Cookie", cookie) : browserHeaders csrf) Nothing >>= expectHttp 200
        void $ runClient env (cGetMe $ mkTC token),
      testCase "cookie proof protects reads and mutations and is bound to the current session" $ withTestAppServer Nothing id $ \env port manager conn -> do
        alice <- setupUser env "alice"
        bob <- setupUser env "bob"
        (_, oldProof, _) <- establishBrowser manager port alice
        (cookie, proof, _) <- establishBrowser manager port bob
        let update = Just $ object ["username" .= ("bob" :: Text), "displayName" .= ("Changed" :: Text)]
            protected method headers = browserRequest manager port method "/users/me" (("Cookie", cookie) : headers) (if method == "PUT" then update else Nothing)
        forM_ ["GET", "PUT"] $ \method ->
          forM_ [[], [("Sec-Fetch-Site", "same-origin")], browserHeaders oldProof, [("Sec-Fetch-Site", "cross-site"), ("X-Jizhang-CSRF", proof)]] $ \headers -> do
            response <- protected method headers
            assertRejected response
            assertNoSecrets [encodeUtf8 alice, encodeUtf8 bob, oldProof, proof, cookie] response
        [Only unchanged] <- query_ conn "SELECT display_name FROM users WHERE username = 'bob'"
        assertBool "rejected mutations do not change the profile" (unchanged /= ("Changed" :: Text))
        protected "PUT" (browserHeaders proof) >>= expectHttp 200
        [Only changed] <- query_ conn "SELECT display_name FROM users WHERE username = 'bob'"
        assertEqual "valid proof performs actual mutation" ("Changed" :: Text) changed
        browserRequest manager port "GET" "/users/me" [("Cookie", cookie), ("Authorization", "Bearer " <> encodeUtf8 alice)] Nothing >>= expectHttp 200,
      testCase "logout revokes retained cookie without emitting a cookie deletion" $ withTestAppServer Nothing id $ \env port manager _ -> do
        token <- setupUser env "alice"
        (cookie, proof, _) <- establishBrowser manager port token
        response <- browserRequest manager port "POST" "/users/me/logout" (("Cookie", cookie) : browserHeaders proof) Nothing
        expectHttp 204 response
        assertEqual "late logout cannot overwrite a newer tab's cookie" [] (setCookies response)
        restored <- browserRequest manager port "GET" "/auth/session" (("Cookie", cookie) : browserHeaders "restore") Nothing
        expectHttp 401 restored
        assertNoSecrets [encodeUtf8 token, cookie, proof] restored
        runClientExpectStatus env status401 (cGetMe $ mkTC token),
      testCase "operator cookies cannot restore or authorize an application session" $ withTestAppServer (Just $ AdminBootstrap "admin" "adminpass123") id $ \_ port manager _ -> do
        response <- browserRequest manager port "POST" "/admin/auth/session/login" [] (Just $ object ["username" .= ("admin" :: Text), "password" .= ("adminpass123" :: Text)])
        expectHttp 200 response
        let cookies = map (B8.takeWhile (/= ';')) $ setCookies response
        assertBool "operator fixture issued cookies" (not $ null cookies)
        let operatorCookies = ("Cookie", B8.intercalate "; " cookies)
        browserRequest manager port "GET" "/auth/session" (operatorCookies : browserHeaders "restore") Nothing >>= expectHttp 401
        browserRequest manager port "GET" "/users/me" (operatorCookies : browserHeaders "synthetic-proof") Nothing >>= expectHttp 401,
      testCase "restore rejects missing or mismatched browser proof and expired persisted sessions" $ withTestAppServer Nothing id $ \env port manager conn -> do
        token <- setupUser env "alice"
        (cookie, proof, _) <- establishBrowser manager port token
        forM_
          [ [],
            [("X-Jizhang-CSRF", "restore")],
            [("Sec-Fetch-Site", "same-origin")],
            browserHeaders proof,
            [("Sec-Fetch-Site", "cross-site"), ("X-Jizhang-CSRF", "restore")]
          ]
          $ \headers ->
            browserRequest manager port "GET" "/auth/session" (("Cookie", cookie) : headers) Nothing >>= assertRejected
        void $ execute_ conn "UPDATE user_sessions SET created_at = now() - interval '2 days', authenticated_at = now() - interval '2 days', expires_at = now() - interval '1 day'"
        browserRequest manager port "GET" "/auth/session" (("Cookie", cookie) : browserHeaders "restore") Nothing >>= expectHttp 401
    ]

browserHeaders :: B8.ByteString -> [Header]
browserHeaders proof = [("Sec-Fetch-Site", "same-origin"), ("X-Jizhang-CSRF", proof)]

browserRequest :: HTTP.Manager -> Int -> B8.ByteString -> String -> [Header] -> Maybe Value -> IO (HTTP.Response LBS.ByteString)
browserRequest manager port method path headers body = do
  request <- HTTP.parseRequest ("http://127.0.0.1:" <> show port <> path)
  HTTP.httpLbs
    request
      { HTTP.method = method,
        HTTP.requestHeaders = headers <> maybe [] (const [("Content-Type", "application/json")]) body,
        HTTP.requestBody = HTTP.RequestBodyLBS $ maybe LBS.empty encode body,
        HTTP.cookieJar = Nothing,
        HTTP.redirectCount = 0
      }
    manager

establishBrowser :: HTTP.Manager -> Int -> Text -> IO (B8.ByteString, B8.ByteString, HTTP.Response LBS.ByteString)
establishBrowser manager port token = do
  response <- browserRequest manager port "POST" "/auth/session" (("Authorization", "Bearer " <> encodeUtf8 token) : browserHeaders "establish") Nothing
  expectHttp 200 response
  assertNoStore response
  cookie <- case setCookies response of
    [value] -> pure value
    _ -> assertFailure "Expected exactly one dedicated application session cookie" >> fail "Missing application cookie"
  let parts = map (B8.map toLower . B8.dropWhile isSpace) $ B8.split ';' cookie
      credential = B8.takeWhile (/= ';') cookie
      name = B8.takeWhile (/= '=') credential
  forM_ ["secure", "httponly", "samesite=strict", "path=/"] $ \attribute ->
    assertBool ("application cookie requires " <> B8.unpack attribute) (attribute `elem` parts)
  assertBool "cookie remains host-only" (not $ any (B8.isPrefixOf "domain=") parts)
  assertBool "application cookie is separate from operator cookies" (name /= "JWT-Cookie" && name /= "XSRF-TOKEN")
  proof <- case eitherDecode (HTTP.responseBody response)
    >>= parseEither
      ( withObject "session receipt" $ \o -> do
          csrf <- o .: "csrfToken"
          user <- o .: "loginUser" :: Parser Value
          pure (csrf :: Text, user)
      ) of
    Right (csrf, _) | not (B8.null $ encodeUtf8 csrf) -> pure $ encodeUtf8 csrf
    _ -> assertFailure "Session receipt must contain a nonempty CSRF token and loginUser" >> fail "Invalid session receipt"
  pure (credential, proof, response)

setCookies :: HTTP.Response body -> [B8.ByteString]
setCookies response = [value | (name, value) <- HTTP.responseHeaders response, name == "Set-Cookie"]

expectHttp :: Int -> HTTP.Response body -> Assertion
expectHttp expected response = assertEqual "HTTP status" expected (statusCode $ HTTP.responseStatus response)

assertRejected :: HTTP.Response body -> Assertion
assertRejected response = assertBool "request rejected by authentication or CSRF policy" (statusCode (HTTP.responseStatus response) `elem` [401, 403])

assertNoStore :: HTTP.Response body -> Assertion
assertNoStore response = assertBool "session response is not cacheable" $ any (B8.isInfixOf "no-store" . B8.map toLower) [value | (name, value) <- HTTP.responseHeaders response, name == "Cache-Control"]

assertNoSecrets :: [B8.ByteString] -> HTTP.Response LBS.ByteString -> Assertion
assertNoSecrets secrets response = forM_ secrets $ \secret ->
  assertBool "response body must not disclose credentials" (not $ secret `B8.isInfixOf` LBS.toStrict (HTTP.responseBody response))
