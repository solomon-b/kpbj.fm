module API.User.VerifyEmailResend.Post.Handler where

--------------------------------------------------------------------------------

import API.User.VerifyEmailResend.Post.Route (ResendForm (..))
import API.User.VerifyEmailSent.Get.Templates.Page (resendForm)
import App.Handler.Error (HandlerError)
import App.Monad (AppM)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.User qualified as User
import Effects.EmailVerification qualified as EmailVerification
import Effects.Turnstile (WithCaptcha (..))
import Effects.Turnstile qualified as Turnstile
import Log qualified
import Lucid qualified
import Turnstile.Types (RemoteIp (..))

--------------------------------------------------------------------------------

-- | Result of the resend verification action.
data ResendResult
  = ResendSuccess
  | ResendError Text

--------------------------------------------------------------------------------

-- | Core business logic for resending a verification email.
--
-- Looks up the user by email and resends the verification email if found.
-- Returns success regardless of whether the email exists (prevents enumeration).
action ::
  ResendForm ->
  ExceptT HandlerError AppM ResendResult
action ResendForm {..} = do
  result <- execQuery (User.getUserByEmail rfEmail)
  case result of
    Left err -> do
      Log.logInfo "Failed to look up user for resend" (show err)
      pure $ ResendError "An error occurred. Please try again."
    Right Nothing -> do
      Log.logInfo "Resend requested for unknown email" (display rfEmail)
      pure ResendSuccess
    Right (Just user) -> do
      resendResult <- lift $ EmailVerification.resendVerification (User.mId user) rfEmail
      case resendResult of
        Left err -> do
          Log.logInfo "Failed to resend verification" (EmailVerification.verificationErrorToText err)
          pure $ ResendError "Failed to send verification email. Please try again."
        Right () -> do
          Log.logInfo "Verification email resent" (display rfEmail)
          pure ResendSuccess

handler ::
  -- | The IP address of the visitor, from the @CF-Connecting-IP@ header
  Maybe Text ->
  WithCaptcha ResendForm ->
  AppM (Lucid.Html ())
handler mClientIp WithCaptcha {wcToken = mToken, wcForm = form} = do
  -- The CAPTCHA check runs before the address lookup, so its result does not
  -- show if an address has an account.
  verdict <- Turnstile.verify mToken (RemoteIp <$> mClientIp)
  case verdict of
    Turnstile.Rejected reason -> do
      -- The form comes back with a new widget, so the visitor can try again.
      mSiteKey <- Turnstile.siteKey
      pure $ do
        errorMessage (Turnstile.visitorMessage reason)
        Lucid.div_ [class_ $ base [Tokens.mt4]] $ resendForm mSiteKey (rfEmail form)
    Turnstile.Passed -> do
      result <- runExceptT $ action form
      case result of
        Left _ -> pure $ errorMessage "An unexpected error occurred. Please try again."
        Right ResendSuccess -> pure successMessage
        Right (ResendError msg) -> pure $ errorMessage msg

--------------------------------------------------------------------------------

-- | Success message fragment returned to HTMX.
successMessage :: Lucid.Html ()
successMessage =
  Lucid.div_ [class_ $ base [Tokens.p4, Tokens.successBg, "border", Tokens.successBorder, Tokens.successText]] $ do
    Lucid.p_ [class_ $ base [Tokens.fontSemibold]] "Verification email sent!"
    Lucid.p_ [class_ $ base [Tokens.textSm, "mt-1"]] "Please check your inbox and spam folder."

-- | Error message fragment returned to HTMX.
errorMessage :: Text -> Lucid.Html ()
errorMessage msg =
  Lucid.div_ [class_ $ base [Tokens.p4, Tokens.errorBg, "border", Tokens.errorBorder, Tokens.errorText]] $ do
    Lucid.p_ [class_ $ base [Tokens.fontSemibold]] "Error"
    Lucid.p_ [class_ $ base [Tokens.textSm, "mt-1"]] $ Lucid.toHtml msg
