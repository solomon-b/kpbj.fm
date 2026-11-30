-- | Handler for POST /user/reset-password
--
-- Processes the password reset form submission.
-- Validates the token, checks password requirements, and updates the password.
-- Invalidates all user sessions after successful password change.
module API.User.ResetPassword.Post.Handler (handler) where

--------------------------------------------------------------------------------

import API.Links (userLinks)
import API.Types (UserRoutes (..))
import API.User.ResetPassword.Post.Route (ResetPasswordForm (..))
import App.AccountForm (checkNewPassword, hashNewPassword)
import App.Handler.Error (HandlerError, logHandlerError)
import App.Monad (AppM)
import Component.Banner qualified as Banner
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Text (Text)
import Data.Text.Display (display)
import Effects.Database.Tables.PasswordResetTokens (Token)
import Effects.PasswordReset qualified as PasswordReset
import Log qualified
import Servant qualified
import Web.HttpApiData qualified as Http

--------------------------------------------------------------------------------

-- | Core business logic for password reset form submission.
--
-- Validates the passwords, consumes the token, and resets the password.
-- Returns the redirect URL and the flash message for the target page.
action ::
  ResetPasswordForm ->
  ExceptT HandlerError AppM (Text, Maybe FlashMessage)
action ResetPasswordForm {..} = do
  case checkNewPassword rpfPassword rpfPasswordConfirm of
    Left err -> do
      Log.logInfo "Password reset form validation failed" (display err)
      pure (resetPageUrl rpfToken, Just $ resetFailed $ display err)
    Right newPassword -> do
      passwordHash <- hashNewPassword newPassword
      resetResult <- lift $ PasswordReset.consumeAndResetPassword rpfToken passwordHash
      case resetResult of
        Left PasswordReset.TokenInvalid -> do
          -- The reset page shows the invalid token page for this token.
          Log.logInfo "Password reset failed" (PasswordReset.passwordResetErrorToText PasswordReset.TokenInvalid)
          pure (resetPageUrl rpfToken, Nothing)
        Left err -> do
          Log.logInfo "Password reset failed" (PasswordReset.passwordResetErrorToText err)
          pure (resetPageUrl rpfToken, Just resetError)
        Right _userId -> do
          Log.logInfo "Password reset successful" (display rpfToken)
          let loginUrl = "/" <> Http.toUrlPiece (userLinks.loginGet Nothing Nothing)
          pure (loginUrl, Just resetSucceeded)

handler ::
  ResetPasswordForm ->
  AppM
    ( Servant.Headers
        '[ Servant.Header "HX-Redirect" Text,
           Servant.Header "Set-Cookie" Text
         ]
        Servant.NoContent
    )
handler form = do
  result <- runExceptT $ action form
  (redirectUrl, mFlash) <- case result of
    Left err -> do
      logHandlerError "Reset password" err
      pure (resetPageUrl form.rpfToken, Just resetError)
    Right r -> pure r
  pure $
    Servant.addHeader redirectUrl $
      maybe Servant.noHeader (Servant.addHeader . flashCookie . Just) mFlash Servant.NoContent

--------------------------------------------------------------------------------

-- | The reset password page for a token.
resetPageUrl :: Token -> Text
resetPageUrl token = "/" <> Http.toUrlPiece (userLinks.resetPasswordGet (Just token))

-- | The banner that the reset password page shows after a failed reset.
resetFailed :: Text -> FlashMessage
resetFailed = FlashMessage Banner.Error "Password Not Reset"

-- | The banner for a reset that failed for a reason other than the form.
resetError :: FlashMessage
resetError = resetFailed "Something went wrong, and your password did not change. Try again."

-- | The banner that the login page shows after a successful reset.
resetSucceeded :: FlashMessage
resetSucceeded = FlashMessage Banner.Success "Password Reset" "Your password was changed. Log in with your new password."
