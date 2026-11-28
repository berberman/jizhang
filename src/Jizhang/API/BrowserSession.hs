{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Jizhang.API.BrowserSession
  ( UserAuthentication,
    ApplicationUserAuth,
    BrowserSessionAuthentication,
    authenticatedUser,
    browserAuthHandler,
    browserSessionAuthHandler,
    browserSessionServer,
    BrowserSessionAPI,
    BrowserSessionRoutes,
  )
where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (FromJSON, ToJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Swagger (ToSchema)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import GHC.Generics (Generic)
import Jizhang.API.App
import Jizhang.API.RequestProtection (enforcePrincipalLimit)
import Jizhang.API.Types (AuthUser (..), User)
import Jizhang.API.User.Projection (schemaUserToApiUser)
import Jizhang.Auth.Security (randomToken, secureEqual)
import Jizhang.Auth.Session (projectActiveUserSession)
import qualified Jizhang.Database.Schema as S
import Jizhang.RequestProtection (Principal (UserPrincipal))
import Network.HTTP.Types.Header (HeaderName, hAuthorization, hCookie)
import Network.Wai (Request, requestHeaders, requestMethod)
import Servant
import Servant.Auth.Server (AuthCheck (..), AuthResult (Authenticated), FromJWT, JWTSettings, ToJWT, jwtAuthCheck, makeJWT, verifyJWT)
import Servant.Server.Experimental.Auth (AuthHandler, AuthServerData, mkAuthHandler)
import Web.Cookie
  ( SetCookie,
    defaultSetCookie,
    parseCookies,
    sameSiteStrict,
    setCookieExpires,
    setCookieHttpOnly,
    setCookieName,
    setCookiePath,
    setCookieSameSite,
    setCookieSecure,
    setCookieValue,
  )

-- Different JSON claims prevent either cookie or bearer from authenticating as the other.
data BrowserClaims = BrowserClaims
  { browserUser :: !AuthUser,
    browserCsrf :: !Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToJWT, FromJWT)

data BrowserSession = BrowserSession
  { csrfToken :: !Text,
    loginUser :: !User
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, ToSchema)

data UserAuthentication = BearerUser !AuthUser | BrowserUser !BrowserClaims | NoUser

authenticatedUser :: UserAuthentication -> Maybe AuthUser
authenticatedUser (BearerUser user) = Just user
authenticatedUser (BrowserUser claims) = Just (browserUser claims)
authenticatedUser NoUser = Nothing

data ApplicationUserAuth

type instance AuthServerData (AuthProtect ApplicationUserAuth) = UserAuthentication

newtype BrowserSessionAuthentication = BrowserSessionAuthentication UserAuthentication

data BrowserSessionAuth

type instance AuthServerData (AuthProtect BrowserSessionAuth) = BrowserSessionAuthentication

type BrowserSessionRoutes =
  "auth"
    :> "session"
    :> ( Post '[JSON] (Headers '[Header "Set-Cookie" SetCookie] BrowserSession)
           :<|> Get '[JSON] BrowserSession
       )

type BrowserSessionAPI = AuthProtect BrowserSessionAuth :> BrowserSessionRoutes

csrfHeader :: HeaderName
csrfHeader = "X-Jizhang-CSRF"

cookieName :: ByteString
cookieName = "__Host-jizhang-session"

browserAuthHandler :: JWTSettings -> AuthHandler Request UserAuthentication
browserAuthHandler settings = mkAuthHandler (liftIO . authenticateUser settings False)

browserSessionAuthHandler :: JWTSettings -> AuthHandler Request BrowserSessionAuthentication
browserSessionAuthHandler settings = mkAuthHandler (fmap BrowserSessionAuthentication . liftIO . authenticateUser settings True)

authenticateUser :: JWTSettings -> Bool -> Request -> IO UserAuthentication
authenticateUser settings sessionRoute request = do
  let headers name = [value | (key, value) <- requestHeaders request, key == name]
      -- A browser cannot spoof Fetch Metadata or send the custom header via a form.
      sameOrigin = headers "Sec-Fetch-Site" == ["same-origin"]
  case headers hAuthorization of
    [_] | not sessionRoute || (sameOrigin && requestMethod request == "POST" && headers csrfHeader == ["establish"]) -> do
      result <- runAuthCheck (jwtAuthCheck settings) request
      pure $ case result of
        Authenticated user -> BearerUser user
        _ -> NoUser
    [] | sameOrigin -> case ([value | field <- headers hCookie, (name, value) <- parseCookies field, name == cookieName], headers csrfHeader) of
      ([token], [proof]) -> do
        claims <- verifyJWT settings token
        pure $ case claims of
          Just bound
            | (sessionRoute && requestMethod request == "GET" && proof == "restore")
                || (not sessionRoute && secureEqual proof (encodeUtf8 $ browserCsrf bound)) ->
                BrowserUser bound
          _ -> NoUser
      _ -> pure NoUser
    _ -> pure NoUser

browserSessionServer :: BrowserSessionAuthentication -> MyServer BrowserSessionRoutes
browserSessionServer (BrowserSessionAuthentication auth) = establish :<|> restore
  where
    establish = case auth of
      BearerUser user -> do
        (account, expiry) <- projectActiveUserSession user $ \row session -> (schemaUserToApiUser row, S._sessionExpiresAt session)
        enforcePrincipalLimit (UserPrincipal $ authUserId user)
        csrf <- liftIO randomToken
        settings <- asks appJWTSettings
        signed <- liftIO $ makeJWT (BrowserClaims user csrf) settings (Just expiry)
        case signed of
          Left _ -> throwError $ err500 {errBody = "Failed to establish browser session"}
          Right token ->
            pure $
              addHeader
                defaultSetCookie
                  { setCookieName = cookieName,
                    setCookieValue = LBS.toStrict token,
                    setCookiePath = Just "/",
                    setCookieSecure = True,
                    setCookieHttpOnly = True,
                    setCookieSameSite = Just sameSiteStrict,
                    setCookieExpires = Just expiry
                  }
                (BrowserSession csrf account)
      _ -> throwError err401
    restore = case auth of
      BrowserUser claims -> do
        let user = browserUser claims
        account <- projectActiveUserSession user $ \row _ -> schemaUserToApiUser row
        enforcePrincipalLimit (UserPrincipal $ authUserId user)
        pure $ BrowserSession (browserCsrf claims) account
      _ -> throwError err401
