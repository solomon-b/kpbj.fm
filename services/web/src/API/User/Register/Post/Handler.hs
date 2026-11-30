module API.User.Register.Post.Handler where

--------------------------------------------------------------------------------

import API.Links (userLinks)
import API.Types (UserRoutes (..))
import API.User.Register.Post.Route (Register (..), RegisterParsed (..))
import App.AccountForm (NewPassword, PasswordError, checkNewPassword, hashNewPassword, termsNotAccepted)
import App.Handler.Error (HandlerError, logHandlerError, throwHandlerFailure)
import App.Monad (AppM)
import Component.Banner (BannerType (Error))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (Display, display)
import Data.Text.Display.Core (Display (..))
import Data.Validation
import Domain.Types.EmailAddress (EmailAddress)
import Effects.Database.Execute (execQueryThrow)
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.EmailVerification qualified as EmailVerification
import Effects.Mailchimp.Sync (SyncOp (..), syncAsync)
import Effects.Turnstile (WithCaptcha)
import Effects.Turnstile qualified as Turnstile
import Hasql.Interpolate (OneRow (..))
import Log qualified
import Network.Socket (SockAddr)
import OrphanInstances.OneRow ()
import OrphanInstances.Servant ()
import Servant qualified
import Turnstile.Types (RemoteIp (..))
import Web.HttpApiData qualified as Http

--------------------------------------------------------------------------------

data ValidationError
  = PasswordRefused PasswordError
  | TermsNotAccepted
  | EmptyDisplayName
  | EmptyFullName

instance Display ValidationError where
  displayBuilder = \case
    PasswordRefused err -> displayBuilder err
    TermsNotAccepted -> displayBuilder termsNotAccepted
    EmptyDisplayName -> "Display name is missing."
    EmptyFullName -> "Full name is missing."

--------------------------------------------------------------------------------

-- | Result type for a registration attempt.
data RegisterResult
  = -- | Registration succeeded — redirect URL.
    RegisterSuccess Text
  | -- | Validation or uniqueness check failed. Has the redirect URL and the
    -- banner that tells the user why.
    RegisterFailure Text FlashMessage

--------------------------------------------------------------------------------

handler ::
  SockAddr ->
  Maybe Text ->
  -- | The IP address of the visitor, from 'App.ClientIp.ClientIpHeader'
  Maybe Text ->
  WithCaptcha Register ->
  AppM
    ( Servant.Headers
        '[ Servant.Header "Set-Cookie" Text,
           Servant.Header "HX-Redirect" Text
         ]
        Servant.NoContent
    )
handler sockAddr mUserAgent mClientIp body = do
  verdict <- Turnstile.check (RemoteIp <$> mClientIp) body
  result <- case verdict of
    Turnstile.Rejected reason req ->
      pure $ RegisterFailure (registerPageUrl req) (registrationFailed (Turnstile.visitorMessage reason))
    Turnstile.Passed req -> do
      outcome <- runExceptT $ action sockAddr mUserAgent req
      case outcome of
        Left err -> do
          logHandlerError "Register" err
          pure $ RegisterFailure (registerPageUrl req) (registrationFailed "Something went wrong. Try again.")
        Right registered -> pure registered
  pure $ case result of
    RegisterSuccess redirectUrl ->
      Servant.noHeader $ Servant.addHeader redirectUrl Servant.NoContent
    RegisterFailure redirectUrl flash ->
      Servant.addHeader (flashCookie (Just flash)) $ Servant.addHeader redirectUrl Servant.NoContent

--------------------------------------------------------------------------------

-- | Core registration business logic.
--
-- Validates the form, checks for existing users, creates the account,
-- and sends a verification email. Returns a 'RegisterResult'.
--
-- This function does not check the CAPTCHA. 'handler' does that first, so
-- call this function only after 'Turnstile.Passed'.
action ::
  SockAddr ->
  Maybe Text ->
  Register ->
  ExceptT HandlerError AppM RegisterResult
action sockAddr mUserAgent req@Register {..} = do
  let registerRedirectUrl = registerPageUrl req
  validationResult <- lift $ validateRequest req
  case validationResult of
    Failure errors -> do
      Log.logInfo "POST /user/register Request validation failure" (Aeson.object ["email" .= urEmail, "displayName" .= urDisplayName, "validationErrors" .= display errors])
      pure $ RegisterFailure registerRedirectUrl $ registrationFailed $ Text.unwords $ map display errors
    Success parsedRequest -> do
      mExisting <- execQueryThrow (User.getUserByEmail urEmail)
      case mExisting of
        Just _ -> do
          Log.logInfo "Email address is already registered." (Aeson.object ["email" .= urEmail])
          pure $ RegisterFailure registerRedirectUrl $ registrationFailed "Your account could not be created. Check your details and try again."
        Nothing ->
          registerNewUser sockAddr mUserAgent parsedRequest urNewsletter

-- | The register page, filled in with the fields of the attempt.
registerPageUrl :: Register -> Text
registerPageUrl Register {..} =
  "/" <> Http.toUrlPiece (userLinks.registerGet (Just urEmail) (Just urDisplayName) (Just urFullName))

-- | The banner that the register page shows after a failed registration.
registrationFailed :: Text -> FlashMessage
registrationFailed = FlashMessage Error "Registration Failed"

-- | Create the user account and send the verification email.
registerNewUser ::
  SockAddr ->
  Maybe Text ->
  RegisterParsed ->
  -- | The visitor asked for the newsletter
  Bool ->
  ExceptT HandlerError AppM RegisterResult
registerNewUser _sockAddr _mUserAgent RegisterParsed {..} newsletterSubscription = do
  Log.logInfo "Registering New User" urpEmail
  OneRow uid <- execQueryThrow $ User.insertUser $ User.ModelInsert urpEmail urpPassword
  mMetadataId <- execQueryThrow $ UserMetadata.insertUserMetadata $ UserMetadata.Insert uid urpDisplayName urpFullName Nothing UserMetadata.User UserMetadata.Automatic UserMetadata.DefaultTheme
  case mMetadataId of
    Nothing -> throwHandlerFailure "User metadata insert failed"
    Just _ -> pure ()
  mUser <- execQueryThrow (User.getUser uid)
  case mUser of
    Nothing ->
      throwHandlerFailure "User not found after registration"
    Just _user -> do
      lift $ when newsletterSubscription (subscribeToNewsletter urpEmail)
      _ <- lift $ EmailVerification.createAndSendVerification uid urpEmail
      let redirectUrl = "/" <> Http.toUrlPiece (userLinks.verifyEmailSentGet (Just urpEmail))
      pure $ RegisterSuccess redirectUrl

--------------------------------------------------------------------------------

-- | Check the password policy, the confirmation of the password, and the
-- agreement to the terms. The browser does not compare the two entries of the
-- password, and a request can come from a script and not from the form. The
-- result has every error, not only the first one.
--
-- The hash of the password is the only expensive step. It runs only when
-- every check passes.
validateRequest :: (MonadIO m) => Register -> m (Validation [ValidationError] RegisterParsed)
validateRequest Register {..} =
  traverse parsed (password <* terms)
  where
    password :: Validation [ValidationError] NewPassword
    password = either (\err -> Failure [PasswordRefused err]) Success (checkNewPassword urPassword urConfirmPassword)

    terms :: Validation [ValidationError] ()
    terms = if urTerms then Success () else Failure [TermsNotAccepted]

    parsed :: (MonadIO m) => NewPassword -> m RegisterParsed
    parsed newPassword = do
      hash <- hashNewPassword newPassword
      pure $ RegisterParsed urEmail hash urDisplayName urFullName

-- | Specialized to 'AppM' rather than the prior polymorphic
-- @(MonadLog m, MonadThrow m, MonadDB m) => m ()@ because 'syncAsync'
-- additionally requires @MonadIO@, @MonadReader r m@, and two @Has@
-- constraints. There is exactly one caller — the registration handler —
-- so the polymorphism was abstraction without a second consumer.
subscribeToNewsletter :: EmailAddress -> AppM ()
subscribeToNewsletter email = do
  Log.logInfo "Subscribing user to newsletter" email
  mSubId <- execQueryThrow (NewsletterSubscribers.insert (NewsletterSubscribers.Insert email))
  forM_ mSubId $ \subId -> syncAsync (Upsert email subId)
  Log.logInfo "Newsletter subscription recorded" email
