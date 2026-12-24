{-# LANGUAGE OverloadedStrings #-}

-- | The IP address of the client of a request.
--
-- In staging and production, nginx is in front of the app. It sets the
-- @X-Real-IP@ header on each request to its @$remote_addr@
-- (@recommendedProxySettings@ in @nixos/nginx.nix@), and it replaces a value
-- that the client sent. For a connection from Cloudflare, the @real_ip@ rules
-- in @nixos/web.nix@ make @$remote_addr@ the address of the visitor. For a
-- connection that goes to the server directly, it is the address of that
-- connection.
--
-- So @X-Real-IP@ is the only header to read. A client that connects to the
-- server directly can set @CF-Connecting-IP@ and @X-Forwarded-For@ to any
-- value.
module App.ClientIp
  ( ClientIpHeader,
    clientIpHeader,
    clientIp,
    clientIpAddress,
  )
where

--------------------------------------------------------------------------------

import App.Auth qualified as Auth
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.IP (IP)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Network.HTTP.Types.Header (HeaderName)
import Network.Socket (SockAddr (..))
import Network.Wai qualified as Wai
import Servant qualified
import Text.Read (readMaybe)

--------------------------------------------------------------------------------

-- | The route combinator that gives a handler the IP address of the client.
-- The value is 'Nothing' when nginx is not in front of the app, as in
-- development.
type ClientIpHeader = Servant.Header "X-Real-IP" Text

-- | The name of the header in 'ClientIpHeader'.
clientIpHeader :: HeaderName
clientIpHeader = "X-Real-IP"

-- | The IP address of the client, as a key for a count of requests.
--
-- With no @X-Real-IP@ header, the key is the address of the connection with
-- no port, so all the connections of one host have one key. Liquidsoap and
-- the development server have no nginx in front of them.
clientIp :: Wai.Request -> ByteString
clientIp req =
  fromMaybe (BS8.pack (show (withoutPort (Wai.remoteHost req)))) $
    lookup clientIpHeader (Wai.requestHeaders req)
  where
    withoutPort :: SockAddr -> SockAddr
    withoutPort = \case
      SockAddrInet _ host -> SockAddrInet 0 host
      SockAddrInet6 _ flow host scope -> SockAddrInet6 0 flow host scope
      addr -> addr

-- | The IP address of the client, as the session row stores it.
--
-- The value of 'ClientIpHeader' comes first. With no header, as in
-- development, the address is the socket peer. A header value that is not an
-- IP address gives 'Nothing'. The socket peer is then nginx, not the client.
clientIpAddress ::
  -- | The value of 'ClientIpHeader'
  Maybe Text ->
  -- | The socket peer, from 'Servant.RemoteHost'
  SockAddr ->
  Maybe IP
clientIpAddress mRealIp sockAddr = case mRealIp of
  Nothing -> Auth.sockAddrIp sockAddr
  Just realIp -> readMaybe (Text.unpack realIp)
