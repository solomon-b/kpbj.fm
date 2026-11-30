module API.User.VerifyEmailResend.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.User.VerifyEmailResend.Post.Handler (handler)
import API.User.VerifyEmailResend.Post.Route (ResendForm (..))
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isNothing)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.EmailVerificationTokens qualified as VerificationTokens
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Turnstile (WithCaptcha (..))
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Lucid qualified
import Test.Database.Helpers (insertTestUser)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Gen.EmailAddress (mkEmailAddressUnsafe)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, it, shouldNotSatisfy, shouldSatisfy)
import Turnstile.Types (Token (..))

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.User.VerifyEmailResend.Post.Handler" $ do
      describe "handler" $ do
        it "creates no verification token when the CAPTCHA check does not pass" test_captchaRejectionCreatesNoToken

--------------------------------------------------------------------------------

-- | A request that does not pass the CAPTCHA check has no effect.
--
-- The test context has no Turnstile keys, so the check rejects the request
-- with no network call. The address has an account, so a handler that skipped
-- the check would create a verification token. The response has the form
-- again, so the visitor can try again.
test_captchaRejectionCreatesNoToken :: TestDBConfig -> IO ()
test_captchaRejectionCreatesNoToken cfg = do
  userInsert <- mkUserInsert "resend-captcha" UserMetadata.User
  let email = mkEmailAddressUnsafe "resend-captcha@test.example.com"
      form =
        WithCaptcha
          { wcToken = Just (Token "XXXX.DUMMY.TOKEN.XXXX"),
            wcForm = ResendForm {rfEmail = email}
          }
  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $
          insertTestUser userInsert
    userId <- liftIO $ expectSetupRight dbResult

    response <- handler Nothing form
    recentToken <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (VerificationTokens.getLastTokenCreatedAt userId 3600)
    liftIO $ do
      let html = LText.toStrict (Lucid.renderText response)
      html `shouldNotSatisfy` Text.isInfixOf "Verification email sent!"
      html `shouldSatisfy` Text.isInfixOf "value=\"resend-captcha@test.example.com\""
      recentToken `shouldSatisfy` either (const False) isNothing
