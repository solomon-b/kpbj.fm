module API.User.ForgotPassword.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.User.ForgotPassword.Post.Handler (action, handler)
import API.User.ForgotPassword.Post.Route (ForgotPasswordForm (..))
import Control.Monad.Catch (try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Maybe (isJust)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.PasswordResetTokens qualified as ResetTokens
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Turnstile (WithCaptcha (..))
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Network.Socket (SockAddr (..))
import Servant qualified
import Test.Database.Helpers (insertTestUser)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Gen.EmailAddress (mkEmailAddressUnsafe)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Turnstile.Types (Token (..))

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.User.ForgotPassword.Post.Handler" $ do
      describe "action" $ do
        it "succeeds for non-existent email (prevents enumeration)" test_succeedsForNonExistentEmail
        it "succeeds for existing user (creates reset token)" test_succeedsForExistingUser

      describe "handler" $ do
        it "creates no reset token when the CAPTCHA check does not pass" test_captchaRejectionCreatesNoToken

--------------------------------------------------------------------------------

testSockAddr :: SockAddr
testSockAddr = SockAddrUnix "test"

--------------------------------------------------------------------------------

-- | Requesting a password reset for a non-existent email still succeeds
-- (prevents email enumeration).
test_succeedsForNonExistentEmail :: TestDBConfig -> IO ()
test_succeedsForNonExistentEmail cfg = do
  let form = ForgotPasswordForm (mkEmailAddressUnsafe "nonexistent@test.example.com")
  bracketAppM cfg $ do
    result <- runExceptT $ action testSockAddr Nothing form
    liftIO $ case result of
      Right () -> pure ()
      Left err -> expectationFailure $ "Expected Right () but got Left: " <> show err

-- | Requesting a password reset for an existing user returns Right.
test_succeedsForExistingUser :: TestDBConfig -> IO ()
test_succeedsForExistingUser cfg = do
  userInsert <- mkUserInsert "forgot-pw-user" UserMetadata.User
  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $
          insertTestUser userInsert
    _ <- liftIO $ expectSetupRight dbResult

    let form = ForgotPasswordForm (mkEmailAddressUnsafe "forgot-pw-user@test.example.com")
    result <- runExceptT $ action testSockAddr Nothing form
    liftIO $ case result of
      Right () -> pure ()
      Left err -> expectationFailure $ "Expected Right () but got Left: " <> show err

-- | A request that does not pass the CAPTCHA check has no effect.
--
-- The test context has no Turnstile keys, so the check rejects the request
-- with no network call. The address has an account, so a handler that skipped
-- the check would create a reset token.
test_captchaRejectionCreatesNoToken :: TestDBConfig -> IO ()
test_captchaRejectionCreatesNoToken cfg = do
  userInsert <- mkUserInsert "forgot-pw-captcha" UserMetadata.User
  let email = mkEmailAddressUnsafe "forgot-pw-captcha@test.example.com"
      form =
        WithCaptcha
          { wcToken = Just (Token "XXXX.DUMMY.TOKEN.XXXX"),
            wcForm = ForgotPasswordForm email
          }
  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $
          insertTestUser userInsert
    _ <- liftIO $ expectSetupRight dbResult

    response <- try $ handler testSockAddr Nothing Nothing Nothing Nothing form
    tokenCount <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ResetTokens.countRecentForEmail email)
    liftIO $ do
      shouldBeFormRedirect response
      tokenCount `shouldSatisfy` either (const False) (== 0)

-- | The response sends the browser to the form page with a flash.
shouldBeFormRedirect :: Either Servant.ServerError a -> IO ()
shouldBeFormRedirect = \case
  Left err -> do
    lookup "HX-Redirect" (Servant.errHeaders err) `shouldBe` Just "/user/forgot-password"
    lookup "Set-Cookie" (Servant.errHeaders err) `shouldSatisfy` isJust
  Right _ -> expectationFailure "Expected the redirect to the form page, got a page"
