module Effects.TurnstileSpec where

--------------------------------------------------------------------------------

import Control.Exception (toException)
import Effects.Turnstile (Reason (..), judge)
import Servant.Client.Core (ClientError (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Turnstile.Client (TurnstileClientError (..))
import Turnstile.Types (ErrorCode (..), SiteverifyResponse (..))

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Effects.Turnstile" $ do
  describe "judge" $ do
    it "passes a response with success" $
      judge (Just (Right (response True []))) `shouldBe` Right ()

    it "rejects a response with no success and keeps the error codes" $
      judge (Just (Right (response False [InvalidInputResponse])))
        `shouldBe` Left (Refused [InvalidInputResponse])

    it "rejects a used token" $
      judge (Just (Right (response False [TimeoutOrDuplicate])))
        `shouldBe` Left (Refused [TimeoutOrDuplicate])

    it "rejects a call that failed" $
      judge (Just (Left connectionError)) `shouldBe` Left Unreachable

    it "rejects a call that timed out" $
      judge Nothing `shouldBe` Left Unreachable

--------------------------------------------------------------------------------

response :: Bool -> [ErrorCode] -> SiteverifyResponse
response ok codes =
  SiteverifyResponse
    { success = ok,
      errorCodes = codes,
      challengeTs = Nothing,
      hostname = Nothing,
      action = Nothing
    }

connectionError :: TurnstileClientError
connectionError = TurnstileClientError (ConnectionError (toException (userError "no route to host")))
