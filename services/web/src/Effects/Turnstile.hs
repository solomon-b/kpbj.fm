{-# LANGUAGE NumericUnderscores #-}

-- | The CAPTCHA check for a public form.
--
-- 'verify' sends the token of the Cloudflare Turnstile widget to the
-- siteverify API. The form handler continues only on 'Passed'.
module Effects.Turnstile
  ( -- * Verdict
    Verdict (..),
    Reason (..),
    judge,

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
import Data.Text qualified as Text
import Log qualified
import Network.HTTP.Client (Manager)
import System.Timeout (timeout)
import Turnstile.Client (TurnstileClientError, siteverify)
import Turnstile.Types (ErrorCode, RemoteIp, SiteverifyResponse (..), Token (..), errorCodeText)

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
