module API.User.Register.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.User.Register.Post.Handler (RegisterResult (..), action, handler)
import API.User.Register.Post.Route (Register (..))
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (isJust)
import Data.Password.Argon2 (mkPassword)
import Data.Text qualified as Text
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.FullName (mkFullNameUnsafe)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Turnstile (WithCaptcha (..))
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
    describe "API.User.Register.Post.Handler" $ do
      describe "action" $ do
        it "returns RegisterFailure for validation errors" test_registrationValidationFailure
        it "returns RegisterFailure for duplicate email" test_registrationDuplicateEmail
        it "registers a new user successfully" test_registersNewUser

      describe "handler" $ do
        it "creates no user and no newsletter row when the CAPTCHA check does not pass" test_captchaRejectionCreatesNothing

--------------------------------------------------------------------------------

testSockAddr :: SockAddr
testSockAddr = SockAddrUnix "test"

-- | Display a RegisterResult for test failure messages.
showRegisterResult :: RegisterResult -> String
showRegisterResult (RegisterSuccess _) = "RegisterSuccess"
showRegisterResult (RegisterFailure _ _) = "RegisterFailure"

-- | Build a valid Register form.
validRegisterForm :: Register
validRegisterForm =
  Register
    { urEmail = mkEmailAddressUnsafe "new-user@test.example.com",
      urPassword = mkPassword "ValidPassword123!",
      urDisplayName = mkDisplayNameUnsafe "New User",
      urFullName = mkFullNameUnsafe "New User Full Name",
      urNewsletter = Nothing
    }

--------------------------------------------------------------------------------

-- | Submitting a register form with an invalid password returns RegisterFailure.
test_registrationValidationFailure :: TestDBConfig -> IO ()
test_registrationValidationFailure cfg = do
  let form = validRegisterForm {urPassword = mkPassword "short"}
  bracketAppM cfg $ do
    result <- runExceptT $ action testSockAddr Nothing form
    liftIO $ case result of
      Right (RegisterFailure _ flash) -> do
        fmType flash `shouldBe` Error
        fmMessage flash `shouldSatisfy` Text.isPrefixOf "Password is invalid: "
      Right other -> expectationFailure $ "Expected RegisterFailure but got: " <> showRegisterResult other
      Left err -> expectationFailure $ "Expected Right RegisterFailure but got Left: " <> show err

-- | Registering with an already-used email returns RegisterFailure.
test_registrationDuplicateEmail :: TestDBConfig -> IO ()
test_registrationDuplicateEmail cfg = do
  userInsert <- mkUserInsert "register-dup" UserMetadata.User
  bracketAppM cfg $ do
    -- Pre-insert a user with the same email
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $
          insertTestUser userInsert
    _ <- liftIO $ expectSetupRight dbResult

    let form = validRegisterForm {urEmail = mkEmailAddressUnsafe "register-dup@test.example.com"}
    result <- runExceptT $ action testSockAddr Nothing form
    liftIO $ case result of
      Right (RegisterFailure _ flash) ->
        flash `shouldBe` FlashMessage Error "Registration Failed" "Your account could not be created. Check your details and try again."
      Right other -> expectationFailure $ "Expected RegisterFailure but got: " <> showRegisterResult other
      Left err -> expectationFailure $ "Expected Right RegisterFailure but got Left: " <> show err

-- | Successful registration creates user and returns RegisterSuccess.
test_registersNewUser :: TestDBConfig -> IO ()
test_registersNewUser cfg = do
  bracketAppM cfg $ do
    let form =
          validRegisterForm
            { urEmail = mkEmailAddressUnsafe "register-success@test.example.com",
              urPassword = mkPassword "ValidPassword123!"
            }
    result <- runExceptT $ action testSockAddr Nothing form
    liftIO $ case result of
      Right (RegisterSuccess _) -> pure ()
      Right other -> expectationFailure $ "Expected RegisterSuccess but got: " <> showRegisterResult other
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err

-- | A request that does not pass the CAPTCHA check has no effect.
--
-- The test context has no Turnstile keys, so the check rejects the request
-- with no network call. The form is valid and asks for the newsletter, so a
-- handler that skipped the check would create a user and a newsletter row.
test_captchaRejectionCreatesNothing :: TestDBConfig -> IO ()
test_captchaRejectionCreatesNothing cfg = do
  let email = mkEmailAddressUnsafe "register-captcha@test.example.com"
      form =
        WithCaptcha
          { wcToken = Just (Token "XXXX.DUMMY.TOKEN.XXXX"),
            wcForm = validRegisterForm {urEmail = email, urNewsletter = Just True}
          }
  bracketAppM cfg $ do
    response <- handler testSockAddr Nothing Nothing form
    mUser <- execQuery (User.getUserByEmail email)
    mSubscriber <- execQuery (NewsletterSubscribers.getByEmail email)
    liftIO $ do
      -- The response sends the browser to the register page with a flash.
      let headers = Servant.getHeaders response
      fmap (BS8.isPrefixOf "/user/register") (lookup "HX-Redirect" headers) `shouldBe` Just True
      lookup "Set-Cookie" headers `shouldSatisfy` isJust
      fmap isJust mUser `shouldBe` Right False
      fmap isJust mSubscriber `shouldBe` Right False
