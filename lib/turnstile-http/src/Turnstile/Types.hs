-- | Types for the Cloudflare Turnstile siteverify API.
--
-- See <https://developers.cloudflare.com/turnstile/get-started/server-side-validation/>.
--
-- 'SecretKey' has a censored 'Show' instance, so the key does not appear in
-- logs.
module Turnstile.Types
  ( -- * Keys
    SiteKey (..),
    SecretKey (..),

    -- * Request
    Token (..),
    RemoteIp (..),
    SiteverifyRequest (..),

    -- * Response
    SiteverifyResponse (..),
    ErrorCode (..),
    errorCodeText,
  )
where

import Data.Aeson (FromJSON (..), (.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time (UTCTime)
import Web.FormUrlEncoded (ToForm (..))
import Web.FormUrlEncoded qualified as Form

--------------------------------------------------------------------------------
-- Keys

-- | The public key of a widget. The page gives it to the Turnstile script.
newtype SiteKey = SiteKey {unSiteKey :: Text}
  deriving stock (Show)
  deriving newtype (Eq)

-- | The secret key of a widget. Only the server holds it.
newtype SecretKey = SecretKey {unSecretKey :: Text}
  deriving newtype (Eq)

instance Show SecretKey where
  show :: SecretKey -> String
  show _ = "**********"

--------------------------------------------------------------------------------
-- Request

-- | The token that the widget puts in the form. A token is valid for 300
-- seconds and for one siteverify call.
newtype Token = Token {unToken :: Text}
  deriving stock (Show)
  deriving newtype (Eq)

-- | The IP address of the visitor.
newtype RemoteIp = RemoteIp {unRemoteIp :: Text}
  deriving stock (Show)
  deriving newtype (Eq)

-- | The body of a siteverify request.
data SiteverifyRequest = SiteverifyRequest
  { secret :: SecretKey,
    response :: Token,
    remoteip :: Maybe RemoteIp
  }

instance ToForm SiteverifyRequest where
  toForm :: SiteverifyRequest -> Form.Form
  toForm req =
    Form.toForm @[(Text, Text)] $
      catMaybes
        [ Just ("secret", req.secret.unSecretKey),
          Just ("response", req.response.unToken),
          (\ip -> ("remoteip", ip.unRemoteIp)) <$> req.remoteip
        ]

--------------------------------------------------------------------------------
-- Response

-- | The body of a siteverify response.
--
-- A failure has only @success@ and @error-codes@. A test secret key returns
-- @example.com@ as the hostname and no action.
data SiteverifyResponse = SiteverifyResponse
  { success :: Bool,
    errorCodes :: [ErrorCode],
    -- | The time at which the visitor solved the challenge.
    challengeTs :: Maybe UTCTime,
    -- | The hostname of the page that showed the widget.
    hostname :: Maybe Text,
    -- | The @action@ that the page gave to the widget.
    action :: Maybe Text
  }
  deriving stock (Show, Eq)

instance FromJSON SiteverifyResponse where
  parseJSON :: Aeson.Value -> Aeson.Parser SiteverifyResponse
  parseJSON = Aeson.withObject "SiteverifyResponse" $ \o ->
    SiteverifyResponse
      <$> o .: "success"
      <*> o .:? "error-codes" .!= []
      <*> o .:? "challenge_ts"
      <*> o .:? "hostname"
      <*> o .:? "action"

-- | A siteverify error code.
data ErrorCode
  = -- | The request had no secret key.
    MissingInputSecret
  | -- | The secret key is not valid.
    InvalidInputSecret
  | -- | The request had no token.
    MissingInputResponse
  | -- | The token is malformed, not valid, or expired.
    InvalidInputResponse
  | -- | The request is malformed.
    BadRequest
  | -- | The token expired, or an earlier call already used it.
    TimeoutOrDuplicate
  | -- | Cloudflare had an internal error.
    InternalError
  | -- | A code that the documentation does not list.
    UnknownErrorCode Text
  deriving stock (Show, Eq)

instance FromJSON ErrorCode where
  parseJSON :: Aeson.Value -> Aeson.Parser ErrorCode
  parseJSON = Aeson.withText "ErrorCode" $ \t -> pure $ case t of
    "missing-input-secret" -> MissingInputSecret
    "invalid-input-secret" -> InvalidInputSecret
    "missing-input-response" -> MissingInputResponse
    "invalid-input-response" -> InvalidInputResponse
    "bad-request" -> BadRequest
    "timeout-or-duplicate" -> TimeoutOrDuplicate
    "internal-error" -> InternalError
    other -> UnknownErrorCode other

-- | The code as Cloudflare writes it.
errorCodeText :: ErrorCode -> Text
errorCodeText = \case
  MissingInputSecret -> "missing-input-secret"
  InvalidInputSecret -> "invalid-input-secret"
  MissingInputResponse -> "missing-input-response"
  InvalidInputResponse -> "invalid-input-response"
  BadRequest -> "bad-request"
  TimeoutOrDuplicate -> "timeout-or-duplicate"
  InternalError -> "internal-error"
  UnknownErrorCode other -> other
