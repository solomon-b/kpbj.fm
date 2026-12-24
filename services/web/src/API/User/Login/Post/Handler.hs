module API.User.Login.Post.Handler where

--------------------------------------------------------------------------------

import API.Links (apiLinks, userLinks)
import API.Types (Routes (..), UserRoutes (..))
import API.User.Login.Post.Route (Login (..))
import App.Auth qualified as Auth
import App.ClientIp (clientIpAddress)
import App.Config (Environment)
import App.Domains qualified as Domains
import App.Handler.Error (HandlerError, logHandlerError, throwHandlerFailure)
import App.Monad (AppM)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Has qualified as Has
import Data.IP (IP)
import Data.Password.Argon2 (PasswordCheck (..), checkPassword)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, nominalDay)
import Domain.Types.EmailAddress (EmailAddress)
import Effects.Database.Execute (execQuery, execQueryThrow)
import Effects.Database.Tables.EmailVerificationTokens qualified as VerificationTokens
import Effects.Database.Tables.User qualified as User
import Log qualified
import Network.Socket (SockAddr)
import Servant qualified
import Web.HttpApiData qualified as Http

--------------------------------------------------------------------------------

-- | Result type for a login attempt.
data LoginResult
  = -- | Successful login: session cookie, redirect URL.
    LoginSuccess Text Text
  | -- | Email not verified — redirect URL to verification-sent page.
    LoginEmailNotVerified Text
  | -- | Invalid credentials — redirect URL back to login page.
    LoginInvalidCredentials Text

--------------------------------------------------------------------------------

-- | Core login business logic.
--
-- Validates credentials, checks email verification, and either creates a new
-- session or reuses an existing one. Returns a 'LoginResult' describing how
-- the handler should respond.
action ::
  -- | The IP address of the client, from 'clientIpAddress'
  Maybe IP ->
  Maybe Text ->
  Login ->
  Maybe Text ->
  ExceptT HandlerError AppM LoginResult
action mClientIp mUserAgent Login {..} redirectQueryParam = do
  mUser <- execQueryThrow (User.getUserByEmail ulEmail)
  case mUser of
    Just user
      | checkPassword ulPassword (User.mPassword user) == PasswordCheckSuccess -> do
          Log.logInfo "Login Attempt" ulEmail
          isVerifiedResult <- execQuery (VerificationTokens.isUserEmailVerified (User.mId user))
          case isVerifiedResult of
            Right (Just _) -> do
              let isRelative url = Text.isPrefixOf "/" url && not (Text.isPrefixOf "//" url)
              let redirectLink = case redirectQueryParam of
                    Just url | isRelative url -> url
                    _ -> "/" <> Http.toUrlPiece apiLinks.rootGet
              buildLoginSuccess mClientIp mUserAgent redirectLink user ulRememberMe
            _ -> do
              Log.logInfo "Login blocked - email not verified" ulEmail
              pure $ LoginEmailNotVerified ("/" <> Http.toUrlPiece (userLinks.verifyEmailSentGet $ Just ulEmail))
    Just _user -> do
      Log.logInfo "Login Attempt" ulEmail
      Log.logInfo "Invalid Credentials" (Aeson.object ["field" .= ("password" :: Text)])
      pure $ LoginInvalidCredentials (loginPageUrl redirectQueryParam ulEmail)
    Nothing -> do
      Log.logInfo "Invalid Credentials" (Aeson.object [("field", "email"), "value" .= ulEmail])
      pure $ LoginInvalidCredentials (loginPageUrl redirectQueryParam ulEmail)

-- | The login page, with the redirect target and the email of the attempt.
loginPageUrl :: Maybe Text -> EmailAddress -> Text
loginPageUrl redirectQueryParam email =
  "/" <> Http.toUrlPiece (userLinks.loginGet redirectQueryParam (Just email))

-- | Build session cookie and redirect URL for a successful login.
--
-- When @rememberMe@ is 'True', creates a 30-day session and emits a
-- persistent cookie with a matching @Max-Age@. Otherwise the upstream
-- 1-day default applies and the cookie is a browser-session cookie.
buildLoginSuccess ::
  -- | The IP address of the client
  Maybe IP ->
  Maybe Text ->
  Text ->
  User.Model ->
  Bool ->
  ExceptT HandlerError AppM LoginResult
buildLoginSuccess mClientIp mUserAgent redirectLink user rememberMe = do
  env <- asks (Has.getter @Environment)
  let duration = if rememberMe then rememberMeDuration else nominalDay
  -- Always create a fresh session (upstream insertServerSession caps at 5 per user)
  result <-
    lift (Auth.loginWithExpiry duration (User.mId user) mClientIp mUserAgent) >>= \case
      Left err -> throwHandlerFailure $ Text.pack $ show err
      Right r -> pure r
  let sessionId = Auth.loginResultSessionId result
      cookieHeader =
        if rememberMe
          then Auth.mkCookieSessionWithMaxAge (Auth.loginResultDuration result) env (Domains.cookieDomainMaybe env) sessionId
          else Auth.mkCookieSession env (Domains.cookieDomainMaybe env) sessionId
  pure $ LoginSuccess cookieHeader redirectLink

-- | Server-side session lifetime when "Remember Me" is checked.
rememberMeDuration :: NominalDiffTime
rememberMeDuration = 30 * nominalDay

handler ::
  SockAddr ->
  Maybe Text ->
  -- | The IP address of the visitor, from 'App.ClientIp.ClientIpHeader'
  Maybe Text ->
  Login ->
  Maybe Text ->
  AppM
    ( Servant.Headers
        '[ Servant.Header "Set-Cookie" Text,
           Servant.Header "HX-Redirect" Text
         ]
        Servant.NoContent
    )
handler sockAddr mUserAgent mRealIp loginForm redirectQueryParam = do
  let mClientIp = clientIpAddress mRealIp sockAddr
  result <- runExceptT $ action mClientIp mUserAgent loginForm redirectQueryParam
  case result of
    Left err -> do
      logHandlerError "Login" err
      pure $
        Servant.addHeader (flashCookie (Just loginErrorFlash)) $
          Servant.addHeader (loginPageUrl redirectQueryParam (ulEmail loginForm)) Servant.NoContent
    Right (LoginSuccess cookieHeader redirectLink) ->
      pure $
        Servant.addHeader cookieHeader $
          Servant.addHeader redirectLink Servant.NoContent
    Right (LoginEmailNotVerified redirectUrl) ->
      pure $ Servant.noHeader $ Servant.addHeader redirectUrl Servant.NoContent
    Right (LoginInvalidCredentials redirectUrl) ->
      pure $
        Servant.addHeader (flashCookie (Just invalidCredentialsFlash)) $
          Servant.addHeader redirectUrl Servant.NoContent

-- | The banner that the login page shows after a failed login.
invalidCredentialsFlash :: FlashMessage
invalidCredentialsFlash = FlashMessage Error "Login Failed" "Your email address or password is invalid."

-- | The banner that the login page shows after a login that failed for a
-- reason other than the credentials.
loginErrorFlash :: FlashMessage
loginErrorFlash = FlashMessage Error "Login Failed" "Something went wrong. Try again."
