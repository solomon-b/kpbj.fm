{-# LANGUAGE NumericUnderscores #-}

-- | The CAPTCHA check for a public form.
--
-- 'check' sends the token of the Cloudflare Turnstile widget to the
-- siteverify API. The form handler continues only on 'Passed'.
--
-- 'WithCaptcha' is abstract. 'check' is the only function that gives the
-- fields of the form, so a handler cannot read them and skip the check.
module Effects.Turnstile
  ( -- * Form
    WithCaptcha,
    withCaptcha,
    siteKey,

    -- * Verdict
    Verdict (..),
    Reason (..),
    judge,
    visitorMessage,

    -- * Check
    check,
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

-- | Make the body of a form from its parts. The route decodes the body with
-- 'fromForm', so only a test of a handler uses this function.
withCaptcha :: Maybe Token -> a -> WithCaptcha a
withCaptcha = WithCaptcha

-- | The site key for the widget of a form. With 'Nothing', the page shows no
-- widget and 'check' rejects the form.
siteKey :: AppM (Maybe SiteKey)
siteKey = asks (fmap tcSiteKey . getter @(Maybe TurnstileConfig))

--------------------------------------------------------------------------------

-- | The result of a CAPTCHA check, with the fields of the form.
--
-- 'Rejected' has the fields so that the handler can show the form again with
-- its values. It must do no other work with them.
data Verdict a
  = Passed a
  | Rejected Reason a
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

-- | Read the result of a siteverify call. 'Nothing' is a timeout. 'Right' is
-- a token that passed.
judge :: Maybe (Either TurnstileClientError SiteverifyResponse) -> Either Reason ()
judge = \case
  Nothing -> Left Unreachable
  Just (Left _) -> Left Unreachable
  Just (Right SiteverifyResponse {success = True}) -> Right ()
  Just (Right SiteverifyResponse {errorCodes = codes}) -> Left (Refused codes)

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

-- | Check the token of a form and give its fields with the result.
--
-- Every 'Rejected' must stop the form handler. There is no environment in
-- which a missing key lets a request pass.
check ::
  -- | The IP address of the visitor
  Maybe RemoteIp ->
  WithCaptcha a ->
  AppM (Verdict a)
check mRemoteIp WithCaptcha {wcToken = mToken, wcForm = form} =
  either (`Rejected` form) (const (Passed form)) <$> verify mToken mRemoteIp

-- | Check the token that a form carried.
verify ::
  -- | The token from the form
  Maybe Token ->
  -- | The IP address of the visitor
  Maybe RemoteIp ->
  AppM (Either Reason ())
verify mToken mRemoteIp = do
  mConfig <- asks (getter @(Maybe TurnstileConfig))
  case (mConfig, mToken) of
    (Nothing, _) -> do
      Log.logAttention_ "Turnstile check rejected: no TURNSTILE_SITE_KEY or TURNSTILE_SECRET_KEY"
      pure (Left NotConfigured)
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
    missingToken :: AppM (Either Reason ())
    missingToken = do
      Log.logInfo_ "Turnstile check rejected: the form had no token"
      pure (Left MissingToken)

    tenSeconds :: Int
    tenSeconds = 10_000_000
