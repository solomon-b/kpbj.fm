-- | Cloudflare Turnstile siteverify client.
--
-- Uses @servant-client@ to derive the request function from the API type in
-- "Turnstile.API".
module Turnstile.Client
  ( -- * Error Type
    TurnstileClientError (..),

    -- * Client Functions
    siteverify,
  )
where

import Data.Proxy (Proxy (..))
import Network.HTTP.Client (Manager)
import Servant.Client qualified as Client
import Turnstile.API (SiteverifyAPI)
import Turnstile.Types
  ( RemoteIp,
    SecretKey,
    SiteverifyRequest (..),
    SiteverifyResponse,
    Token,
  )

-- | An error from a siteverify call, wrapping the underlying 'Client.ClientError'.
newtype TurnstileClientError = TurnstileClientError {unTurnstileClientError :: Client.ClientError}
  deriving stock (Show)

-- | Base URL for the Turnstile API.
turnstileBaseUrl :: Client.BaseUrl
turnstileBaseUrl =
  Client.BaseUrl
    { Client.baseUrlScheme = Client.Https,
      Client.baseUrlHost = "challenges.cloudflare.com",
      Client.baseUrlPort = 443,
      Client.baseUrlPath = ""
    }

-- | Derive the client function from the 'SiteverifyAPI' type.
siteverifyClient :: SiteverifyRequest -> Client.ClientM SiteverifyResponse
siteverifyClient = Client.client (Proxy :: Proxy SiteverifyAPI)

-- | Check a widget token.
--
-- Sends a @POST /turnstile/v0/siteverify@ request. A 'Right' means that
-- Cloudflare answered. Read 'Turnstile.Types.success' to see if the token
-- passed.
--
-- The call has no timeout of its own. The caller sets one.
siteverify ::
  -- | HTTP connection manager (use 'Network.HTTP.Client.TLS.newTlsManager' to create one)
  Manager ->
  -- | Secret key of the widget
  SecretKey ->
  -- | Token from the form
  Token ->
  -- | IP address of the visitor
  Maybe RemoteIp ->
  IO (Either TurnstileClientError SiteverifyResponse)
siteverify manager secret token mRemoteIp = do
  let env = Client.mkClientEnv manager turnstileBaseUrl
      req = SiteverifyRequest {secret = secret, response = token, remoteip = mRemoteIp}
  result <- Client.runClientM (siteverifyClient req) env
  pure $ case result of
    Left err -> Left (TurnstileClientError err)
    Right resp -> Right resp
