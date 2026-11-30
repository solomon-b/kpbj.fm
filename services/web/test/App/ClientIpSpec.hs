module App.ClientIpSpec (spec) where

--------------------------------------------------------------------------------

import App.ClientIp (clientIp)
import Network.HTTP.Types.Header (RequestHeaders)
import Network.Socket (SockAddr (..), tupleToHostAddress)
import Network.Wai qualified as Wai
import Test.Hspec (Spec, describe, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "App.ClientIp" $ do
  describe "clientIp" $ do
    it "reads the X-Real-IP header" $
      clientIp (request 40000 [("X-Real-IP", "203.0.113.7")]) `shouldBe` "203.0.113.7"

    it "ignores the headers that a client can set" $
      clientIp
        ( request
            40000
            [ ("CF-Connecting-IP", "198.51.100.1"),
              ("X-Forwarded-For", "198.51.100.2, 203.0.113.7"),
              ("X-Real-IP", "203.0.113.7")
            ]
        )
        `shouldBe` "203.0.113.7"

    it "gives one key to all the connections of a host with no X-Real-IP header" $
      clientIp (request 40000 [("CF-Connecting-IP", "198.51.100.1")])
        `shouldBe` clientIp (request 40001 [("CF-Connecting-IP", "198.51.100.9")])

--------------------------------------------------------------------------------

-- | A request from 127.0.0.1 with the given source port and headers.
request :: Word -> RequestHeaders -> Wai.Request
request port headers =
  Wai.defaultRequest
    { Wai.remoteHost = SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)),
      Wai.requestHeaders = headers
    }
