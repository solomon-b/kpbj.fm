module Effects.TurnstileSpec where

--------------------------------------------------------------------------------

import Control.Exception (toException)
import Effects.Turnstile (Reason (..), Verdict (..), judge)
import Servant.Client.Core (ClientError (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Turnstile.Client (TurnstileClientError (..))
import Turnstile.Types (ErrorCode (..), SiteverifyResponse (..))

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Effects.Turnstile" $ do
  describe "judge" $ do
    it "passes a response with success" $
      judge (Just (Right (response True []))) `shouldBe` Passed

    it "rejects a response with no success and keeps the error codes" $
      judge (Just (Right (response False [InvalidInputResponse])))
        `shouldBe` Rejected (Refused [InvalidInputResponse])

    it "rejects a used token" $
      judge (Just (Right (response False [TimeoutOrDuplicate])))
        `shouldBe` Rejected (Refused [TimeoutOrDuplicate])

    it "rejects a call that failed" $
      judge (Just (Left connectionError)) `shouldBe` Rejected Unreachable

    it "rejects a call that timed out" $
      judge Nothing `shouldBe` Rejected Unreachable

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
