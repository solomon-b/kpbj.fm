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
import Effects.Turnstile (withCaptcha)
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
import Web.FormUrlEncoded (fromForm, toForm)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.User.Register.Post.Handler" $ do
      describe "action" $ do
        it "returns RegisterFailure for validation errors" test_registrationValidationFailure
        it "returns RegisterFailure for duplicate email" test_registrationDuplicateEmail
        it "registers a new user successfully" test_registersNewUser
        it "refuses a confirmation that is not the same as the password" $ \cfg ->
          expectRefused
            cfg
            validRegisterForm
              { urEmail = mkEmailAddressUnsafe "register-mismatch@test.example.com",
                urConfirmPassword = mkPassword "OtherPassword123!"
              }
            "Passwords do not match."
        it "refuses a form with no agreement to the terms" $ \cfg ->
          expectRefused
            cfg
            validRegisterForm
              { urEmail = mkEmailAddressUnsafe "register-no-terms@test.example.com",
                urTerms = False
              }
            "You must agree to the Terms of Service and the Privacy Policy."
        it "reports the two problems in one message" $ \cfg ->
          expectRefused
            cfg
            validRegisterForm
              { urEmail = mkEmailAddressUnsafe "register-both@test.example.com",
                urConfirmPassword = mkPassword "OtherPassword123!",
                urTerms = False
              }
            "Passwords do not match. You must agree to the Terms of Service and the Privacy Policy."

      describe "form decoder" $ do
        it "reads the confirmation and the terms box" $ \cfg ->
          case decodeRegister [("confirmPassword", "ValidPassword123!"), ("terms", "on")] of
            Right form -> do
              urTerms form `shouldBe` True
              urNewsletter form `shouldBe` False
              -- The action accepts the form only if the decoder read the
              -- confirmation.
              bracketAppM cfg $ do
                result <- runExceptT $ action testSockAddr Nothing form {urEmail = mkEmailAddressUnsafe "register-decoded@test.example.com"}
                liftIO $ case result of
                  Right (RegisterSuccess _) -> pure ()
                  Right other -> expectationFailure $ "Expected RegisterSuccess but got: " <> showRegisterResult other
                  Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> Text.unpack message
        it "reads a terms value that is not the value of a checked box as no agreement" $ \_cfg ->
          case decodeRegister [("confirmPassword", "ValidPassword123!"), ("terms", "false")] of
            Right form -> urTerms form `shouldBe` False
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> Text.unpack message
        it "decodes a form with no confirmation and no terms box, so that the handler can refuse it" $ \cfg ->
          case decodeRegister [] of
            Right form -> do
              urTerms form `shouldBe` False
              expectRefused
                cfg
                form {urEmail = mkEmailAddressUnsafe "register-bare@test.example.com"}
                "Passwords do not match. You must agree to the Terms of Service and the Privacy Policy."
            Left message -> expectationFailure $ "Expected the form to decode, got: " <> Text.unpack message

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
      urConfirmPassword = mkPassword "ValidPassword123!",
      urDisplayName = mkDisplayNameUnsafe "New User",
      urFullName = mkFullNameUnsafe "New User Full Name",
      urNewsletter = False,
      urTerms = True
    }

-- | Decode a register form that has the required fields and these other
-- fields.
decodeRegister :: [(Text.Text, Text.Text)] -> Either Text.Text Register
decodeRegister extra =
  fromForm . toForm $
    [ ("email", "decode@test.example.com"),
      ("password", "ValidPassword123!"),
      ("displayName", "New User"),
      ("fullName", "New User Full Name")
    ]
      <> extra

-- | Expect that the action refuses the form with this message and creates no
-- user for the address of the form.
expectRefused :: TestDBConfig -> Register -> Text.Text -> IO ()
expectRefused cfg form message =
  bracketAppM cfg $ do
    result <- runExceptT $ action testSockAddr Nothing form
    mUser <- execQuery (User.getUserByEmail (urEmail form))
    liftIO $ do
      case result of
        Right (RegisterFailure _ flash) ->
          flash `shouldBe` FlashMessage Error "Registration Failed" message
        Right other -> expectationFailure $ "Expected RegisterFailure but got: " <> showRegisterResult other
        Left err -> expectationFailure $ "Expected Right RegisterFailure but got Left: " <> show err
      fmap isJust mUser `shouldBe` Right False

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
        withCaptcha
          (Just (Token "XXXX.DUMMY.TOKEN.XXXX"))
          validRegisterForm {urEmail = email, urNewsletter = True}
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
