-- | Integration test against the live siteverify endpoint.
--
-- Uses the test keys from
-- <https://developers.cloudflare.com/turnstile/troubleshooting/testing/>, so
-- it needs no account. It needs the network, so it runs only when the
-- TURNSTILE_LIVE_TEST env var is set.
module Turnstile.IntegrationSpec where

import Network.HTTP.Client (Manager)
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (lookupEnv)
import Test.Hspec (Spec, describe, expectationFailure, it, pendingWith, shouldBe)
import Turnstile.Client (siteverify)
import Turnstile.Types
  ( ErrorCode (..),
    SecretKey (..),
    SiteverifyResponse (..),
    Token (..),
  )

-- | Helper to get a manager, or skip the test.
withLiveTurnstile :: (Manager -> IO ()) -> IO ()
withLiveTurnstile action = do
  mFlag <- lookupEnv "TURNSTILE_LIVE_TEST"
  case mFlag of
    Nothing -> pendingWith "TURNSTILE_LIVE_TEST not set, skipping integration test"
    Just _ -> newTlsManager >>= action

-- | The token that every test site key produces.
dummyToken :: Token
dummyToken = Token "XXXX.DUMMY.TOKEN.XXXX"

-- | Run siteverify with a test secret key and return the response.
verifyWith :: Manager -> SecretKey -> IO SiteverifyResponse
verifyWith mgr secret = do
  result <- siteverify mgr secret dummyToken Nothing
  case result of
    Right resp -> pure resp
    Left err -> do
      expectationFailure ("siteverify failed: " <> show err)
      fail "unreachable"

spec :: Spec
spec =
  describe "siteverify with the Cloudflare test keys" $ do
    it "passes with the secret key that always passes" $ withLiveTurnstile $ \mgr -> do
      resp <- verifyWith mgr (SecretKey "1x0000000000000000000000000000000AA")
      resp.success `shouldBe` True
      resp.errorCodes `shouldBe` []

    it "fails with the secret key that always fails" $ withLiveTurnstile $ \mgr -> do
      resp <- verifyWith mgr (SecretKey "2x0000000000000000000000000000000AA")
      resp.success `shouldBe` False
      resp.errorCodes `shouldBe` [InvalidInputResponse]

    it "reports a used token with the secret key for spent tokens" $ withLiveTurnstile $ \mgr -> do
      resp <- verifyWith mgr (SecretKey "3x0000000000000000000000000000000AA")
      resp.success `shouldBe` False
      resp.errorCodes `shouldBe` [TimeoutOrDuplicate]
