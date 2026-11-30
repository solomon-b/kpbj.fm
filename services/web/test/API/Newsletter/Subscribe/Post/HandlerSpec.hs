module API.Newsletter.Subscribe.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.Newsletter.Subscribe.Post.Handler (SubscribeResult (..), action, handler, resultResponse)
import API.Newsletter.Subscribe.Post.Route (SubscribeForm (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Turnstile (WithCaptcha (..))
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Lucid qualified
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Gen.EmailAddress (mkEmailAddressUnsafe)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotSatisfy, shouldSatisfy)
import Turnstile.Types (SiteKey (..), Token (..))
import Web.FormUrlEncoded (fromForm, toForm)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Newsletter.Subscribe.Post.Handler" $ do
      describe "form decoder" $ do
        it "refuses a malformed email with a message for the user" $
          const test_invalidEmail
      describe "action" $ do
        it "returns SubscribeSuccess and inserts a new subscriber" test_validEmailInserts
        it "returns SubscribeSuccess on duplicate without inserting twice" test_duplicateEmailNoOp
      describe "handler" $ do
        it "adds no subscriber when the CAPTCHA check does not pass" test_captchaRejectionAddsNothing
      describe "resultResponse" $ do
        it "returns the form with the banner for a bounced address" $
          const test_bouncedAddressKeepsForm

--------------------------------------------------------------------------------

test_invalidEmail :: IO ()
test_invalidEmail =
  case decoded of
    Left message -> message `shouldBe` "Please enter a valid email address."
    Right form -> expectationFailure $ "Expected a decode error, got " <> show form
  where
    decoded :: Either Text SubscribeForm
    decoded = fromForm (toForm [("email" :: Text, "not-an-email" :: Text)])

test_validEmailInserts :: TestDBConfig -> IO ()
test_validEmailInserts cfg = bracketAppM cfg $ do
  let email = mkEmailAddressUnsafe "fresh-subscriber@test.example.com"
  let form = SubscribeForm {sfEmail = email}
  result <- runExceptT (action form)
  case result of
    Right SubscribeSuccess -> do
      countResult <-
        runDB $
          TRX.transaction TRX.ReadCommitted TRX.Read $
            TRX.statement () (NewsletterSubscribers.countByEmail email)
      liftIO $ case countResult of
        Right c -> c `shouldBe` 1
        Left e -> expectationFailure $ "DB error: " <> show e
    other -> liftIO . expectationFailure $ "Expected Right SubscribeSuccess, got " <> show other

test_duplicateEmailNoOp :: TestDBConfig -> IO ()
test_duplicateEmailNoOp cfg = bracketAppM cfg $ do
  let email = mkEmailAddressUnsafe "dup-subscriber@test.example.com"
  let form = SubscribeForm {sfEmail = email}
  _ <- runExceptT (action form)
  result <- runExceptT (action form)
  case result of
    Right SubscribeSuccess -> do
      countResult <-
        runDB $
          TRX.transaction TRX.ReadCommitted TRX.Read $
            TRX.statement () (NewsletterSubscribers.countByEmail email)
      liftIO $ case countResult of
        Right c -> c `shouldBe` 1
        Left e -> expectationFailure $ "DB error: " <> show e
    other -> liftIO . expectationFailure $ "Expected Right SubscribeSuccess, got " <> show other

-- | The response for a bounced address has the form, so the swap of
-- @#newsletter-signup@ does not remove it.
test_bouncedAddressKeepsForm :: IO ()
test_bouncedAddressKeepsForm = do
  html `shouldSatisfy` Text.isInfixOf "Address previously bounced"
  html `shouldSatisfy` Text.isInfixOf "id=\"newsletter-signup\""
  html `shouldSatisfy` Text.isInfixOf "value=\"bounced-subscriber@test.example.com\""
  html `shouldSatisfy` Text.isInfixOf "data-sitekey=\"1x00000000000000000000AA\""
  where
    html :: Text
    html = LText.toStrict (Lucid.renderText (resultResponse (Just siteKey) form SubscribeBlockedCleaned))

    siteKey :: SiteKey
    siteKey = SiteKey "1x00000000000000000000AA"

    form :: SubscribeForm
    form = SubscribeForm {sfEmail = mkEmailAddressUnsafe "bounced-subscriber@test.example.com"}

-- | A request that does not pass the CAPTCHA check has no effect.
--
-- The test context has no Turnstile keys, so the check rejects the request
-- with no network call. The response has the form again, with the address,
-- and an error banner.
test_captchaRejectionAddsNothing :: TestDBConfig -> IO ()
test_captchaRejectionAddsNothing cfg = bracketAppM cfg $ do
  let email = mkEmailAddressUnsafe "captcha-subscriber@test.example.com"
      form =
        WithCaptcha
          { wcToken = Just (Token "XXXX.DUMMY.TOKEN.XXXX"),
            wcForm = SubscribeForm {sfEmail = email}
          }
  response <- handler Nothing form
  countResult <-
    runDB $
      TRX.transaction TRX.ReadCommitted TRX.Read $
        TRX.statement () (NewsletterSubscribers.countByEmail email)
  liftIO $ do
    let html = LText.toStrict (Lucid.renderText response)
    html `shouldSatisfy` Text.isInfixOf "Subscription Failed"
    html `shouldSatisfy` Text.isInfixOf "value=\"captcha-subscriber@test.example.com\""
    html `shouldNotSatisfy` Text.isInfixOf "Thanks for subscribing!"
    case countResult of
      Right c -> c `shouldBe` 0
      Left e -> expectationFailure $ "DB error: " <> show e
