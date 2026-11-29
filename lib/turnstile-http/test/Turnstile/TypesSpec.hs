-- | Pure encoding and decoding tests for the siteverify types.
--
-- The response bodies are the examples in the Cloudflare documentation.
module Turnstile.TypesSpec where

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (ByteString)
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Test.Hspec (Spec, describe, it, shouldBe)
import Turnstile.Types
  ( ErrorCode (..),
    RemoteIp (..),
    SecretKey (..),
    SiteverifyRequest (..),
    SiteverifyResponse (..),
    Token (..),
    errorCodeText,
  )
import Web.FormUrlEncoded qualified as Form

spec :: Spec
spec = do
  describe "SiteverifyResponse FromJSON" $ do
    it "decodes a success" $ do
      let body :: ByteString
          body =
            "{\"success\":true,\"challenge_ts\":\"2022-02-28T15:14:30.096Z\",\"hostname\":\"example.com\",\"error-codes\":[],\"action\":\"login\",\"cdata\":\"sessionid-123456789\",\"metadata\":{\"ephemeral_id\":\"x:9f78e0ed210960d7693b167e\"}}"
      solved <- iso8601ParseM @_ @UTCTime "2022-02-28T15:14:30.096Z"
      Aeson.decode body
        `shouldBe` Just
          SiteverifyResponse
            { success = True,
              errorCodes = [],
              challengeTs = Just solved,
              hostname = Just "example.com",
              action = Just "login"
            }

    it "decodes a failure" $ do
      let body :: ByteString
          body = "{\"success\":false,\"error-codes\":[\"invalid-input-response\"]}"
      Aeson.decode body
        `shouldBe` Just
          SiteverifyResponse
            { success = False,
              errorCodes = [InvalidInputResponse],
              challengeTs = Nothing,
              hostname = Nothing,
              action = Nothing
            }

    it "decodes a used token" $ do
      let body :: ByteString
          body = "{\"success\":false,\"error-codes\":[\"timeout-or-duplicate\"]}"
      fmap (.errorCodes) (Aeson.decode @SiteverifyResponse body)
        `shouldBe` Just [TimeoutOrDuplicate]

    it "keeps a code that the documentation does not list" $ do
      let body :: ByteString
          body = "{\"success\":false,\"error-codes\":[\"new-code\"]}"
      fmap (.errorCodes) (Aeson.decode @SiteverifyResponse body)
        `shouldBe` Just [UnknownErrorCode "new-code"]

  describe "ErrorCode" $ do
    it "round-trips each documented code through its text" $ do
      let codes =
            [ MissingInputSecret,
              InvalidInputSecret,
              MissingInputResponse,
              InvalidInputResponse,
              BadRequest,
              TimeoutOrDuplicate,
              InternalError
            ]
      traverse (Aeson.decode . Aeson.encode . errorCodeText) codes
        `shouldBe` Just codes

  describe "SiteverifyRequest ToForm" $ do
    it "encodes the secret, the token, and the IP address" $ do
      let req =
            SiteverifyRequest
              { secret = SecretKey "the-secret",
                response = Token "the-token",
                remoteip = Just (RemoteIp "203.0.113.7")
              }
      Form.toForm req
        `shouldBe` Form.toForm
          [ ("secret" :: String, "the-secret" :: String),
            ("response", "the-token"),
            ("remoteip", "203.0.113.7")
          ]

    it "leaves out the IP address when there is none" $ do
      let req =
            SiteverifyRequest
              { secret = SecretKey "the-secret",
                response = Token "the-token",
                remoteip = Nothing
              }
      Form.toForm req
        `shouldBe` Form.toForm
          [ ("secret" :: String, "the-secret" :: String),
            ("response", "the-token")
          ]
