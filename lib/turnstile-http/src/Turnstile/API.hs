-- | Servant API type for the Cloudflare Turnstile siteverify endpoint.
--
-- "Turnstile.Client" uses this type to derive the request function with
-- @servant-client@.
module Turnstile.API
  ( SiteverifyAPI,
  )
where

import Servant.API (FormUrlEncoded, JSON, Post, ReqBody, (:>))
import Turnstile.Types (SiteverifyRequest, SiteverifyResponse)

-- | @POST /turnstile/v0/siteverify@
--
-- Checks a widget token. The response is JSON with status 200 for a token
-- that passes and for a token that fails.
type SiteverifyAPI =
  "turnstile"
    :> "v0"
    :> "siteverify"
    :> ReqBody '[FormUrlEncoded] SiteverifyRequest
    :> Post '[JSON] SiteverifyResponse
