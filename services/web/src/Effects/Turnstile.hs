{-# LANGUAGE NumericUnderscores #-}

-- | The CAPTCHA check for a public form.
--
-- 'verify' sends the token of the Cloudflare Turnstile widget to the
-- siteverify API. The form handler continues only on 'Passed'.
module Effects.Turnstile
  ( -- * Form
    WithCaptcha (..),
    siteKey,

    -- * Verdict
    Verdict (..),
    Reason (..),
    judge,
    visitorMessage,

    -- * Check
    verify,
  )
where

--------------------------------------------------------------------------------

import App.CustomContext (TurnstileConfig (..))
import App.Monad (AppM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Has (getter)
import Data.Text (Text)
import Data.Text qualified as Text
import Log qualified
import Network.HTTP.Client (Manager)
import System.Timeout (timeout)
import Turnstile.Client (TurnstileClientError, siteverify)
import Turnstile.Types (ErrorCode, RemoteIp, SiteKey, SiteverifyResponse (..), Token (..), errorCodeText)
import Web.FormUrlEncoded (FromForm (..))
import Web.FormUrlEncoded qualified as FormUrlEncoded

--------------------------------------------------------------------------------

-- | The body of a form that has a Turnstile widget: the token of the widget
-- and the fields of the form.
--
-- The token is optional here on purpose. A body with no token still decodes,
-- so the handler rejects it with its usual response, which makes a new
-- widget. A decode failure would leave the form on the page with a used token.
data WithCaptcha a = WithCaptcha
  { wcToken :: Maybe Token,
    wcForm :: a
  }
  deriving stock (Show, Eq)

instance (FromForm a) => FromForm (WithCaptcha a) where
  fromForm :: FormUrlEncoded.Form -> Either Text (WithCaptcha a)
  fromForm f =
    WithCaptcha
      <$> fmap (fmap Token) (FormUrlEncoded.parseMaybe "cf-turnstile-response" f)
      <*> fromForm f

-- | The site key for the widget of a form. With 'Nothing', the page shows no
-- widget and 'verify' rejects the form.
siteKey :: AppM (Maybe SiteKey)
siteKey = asks (fmap tcSiteKey . getter @(Maybe TurnstileConfig))

--------------------------------------------------------------------------------

-- | The result of a CAPTCHA check.
data Verdict
  = Passed
  | Rejected Reason
  deriving stock (Show, Eq)

-- | Why a CAPTCHA check did not pass.
data Reason
  = -- | The server has no Turnstile keys.
    NotConfigured
  | -- | The form had no token, or a blank one.
    MissingToken
  | -- | Cloudflare refused the token.
    Refused [ErrorCode]
  | -- | The siteverify call failed or timed out.
    Unreachable
  deriving stock (Show, Eq)

-- | Read the result of a siteverify call. 'Nothing' is a timeout.
judge :: Maybe (Either TurnstileClientError SiteverifyResponse) -> Verdict
judge = \case
  Nothing -> Rejected Unreachable
  Just (Left _) -> Rejected Unreachable
  Just (Right SiteverifyResponse {success = True}) -> Passed
  Just (Right SiteverifyResponse {errorCodes = codes}) -> Rejected (Refused codes)

-- | The text that tells the visitor why the form did not go through.
visitorMessage :: Reason -> Text
visitorMessage = \case
  MissingToken -> notConfirmed
  Refused _ -> notConfirmed
  NotConfigured -> notAvailable
  Unreachable -> notAvailable
  where
    notConfirmed :: Text
    notConfirmed = "We could not confirm that you are a person. Try again."

    notAvailable :: Text
    notAvailable = "This form is not available at this time. Try again later."

--------------------------------------------------------------------------------

-- | Check the token that a form carried.
--
-- Every 'Rejected' must stop the form handler. There is no environment in
-- which a missing key lets a request pass.
verify ::
  -- | The token from the form
  Maybe Token ->
  -- | The IP address of the visitor
  Maybe RemoteIp ->
  AppM Verdict
verify mToken mRemoteIp = do
  mConfig <- asks (getter @(Maybe TurnstileConfig))
  case (mConfig, mToken) of
    (Nothing, _) -> do
      Log.logAttention_ "Turnstile check rejected: no TURNSTILE_SITE_KEY or TURNSTILE_SECRET_KEY"
      pure (Rejected NotConfigured)
    (Just _, Nothing) -> missingToken
    (Just _, Just (Token token)) | Text.null (Text.strip token) -> missingToken
    (Just config, Just token) -> do
      manager <- asks (getter @Manager)
      result <- liftIO $ timeout tenSeconds (siteverify manager config.tcSecretKey token mRemoteIp)
      case result of
        Nothing -> Log.logAttention_ "Turnstile siteverify timed out"
        Just (Left err) -> Log.logAttention "Turnstile siteverify failed" (show err)
        Just (Right SiteverifyResponse {success = True}) -> pure ()
        Just (Right SiteverifyResponse {errorCodes = codes}) ->
          Log.logInfo "Turnstile refused the token" (Aeson.object ["error_codes" .= map errorCodeText codes])
      pure (judge result)
  where
    missingToken :: AppM Verdict
    missingToken = do
      Log.logInfo_ "Turnstile check rejected: the form had no token"
      pure (Rejected MissingToken)

    tenSeconds :: Int
    tenSeconds = 10_000_000
