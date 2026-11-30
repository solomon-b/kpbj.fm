{-# LANGUAGE OverloadedRecordDot #-}

-- | Handler for @POST /api/newsletter/subscribe@.
--
-- Inserts into @newsletter_subscribers@, and
-- returns either a thank-you HTML fragment (which HTMX swaps in for the
-- form) or the form again with an OOB banner. The form decoder refuses an invalid address. Duplicate emails are silently treated as
-- success so subscribers never see "you're already subscribed".
module API.Newsletter.Subscribe.Post.Handler (handler, action, resultResponse, SubscribeResult (..)) where

--------------------------------------------------------------------------------

import API.Links (apiLinks)
import API.Newsletter.Subscribe.Post.Route (SubscribeForm (..))
import API.Newsletter.Subscribe.Post.Templates (signupForm, thanksFragment)
import API.Types (Routes (..))
import App.Handler.Error (HandlerError, handleHtmlErrors)
import App.Monad (AppM)
import Component.Banner (BannerType (..), renderBanner)
import Component.Captcha qualified as Captcha
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text.Display (display)
import Effects.Database.Execute (execQueryThrow)
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Effects.Mailchimp.Sync (SyncOp (..), syncAsync)
import Effects.Turnstile (WithCaptcha (..))
import Effects.Turnstile qualified as Turnstile
import Log qualified
import Lucid qualified
import Turnstile.Types (RemoteIp (..), SiteKey)

--------------------------------------------------------------------------------

-- | Outcome of a newsletter subscribe attempt.
data SubscribeResult
  = -- | Email was either inserted fresh or already existed.
    SubscribeSuccess
  | -- | Email matches an existing tombstoned row whose Mailchimp status is
    -- @cleaned@ (a hard bounce). Mailchimp won't accept re-subscribe via API,
    -- so we surface a friendly message asking the user to contact us.
    SubscribeBlockedCleaned
  deriving stock (Show, Eq)

--------------------------------------------------------------------------------

handler ::
  -- | The IP address of the visitor, from the @CF-Connecting-IP@ header
  Maybe Text ->
  WithCaptcha SubscribeForm ->
  AppM (Lucid.Html ())
handler mClientIp WithCaptcha {wcToken = mToken, wcForm = form} =
  handleHtmlErrors "Newsletter Subscribe" apiLinks.rootGet $ do
    verdict <- lift $ Turnstile.verify mToken (RemoteIp <$> mClientIp)
    case verdict of
      Turnstile.Rejected reason -> do
        -- The form comes back with a new widget that loads at once, so the
        -- visitor can try again.
        mSiteKey <- lift Turnstile.siteKey
        pure $ do
          signupForm Captcha.OnArrival mSiteKey (Just (sfEmail form))
          renderBanner Error "Subscription Failed" (Turnstile.visitorMessage reason)
      Turnstile.Passed -> do
        mSiteKey <- lift Turnstile.siteKey
        resultResponse mSiteKey form <$> action form

-- | The response for the result of 'action'.
resultResponse ::
  -- | The site key for the widget of a form that comes back
  Maybe SiteKey ->
  SubscribeForm ->
  SubscribeResult ->
  Lucid.Html ()
resultResponse mSiteKey form = \case
  SubscribeSuccess -> thanksFragment
  SubscribeBlockedCleaned -> do
    -- The form comes back, so the visitor can try a different address.
    signupForm Captcha.OnArrival mSiteKey (Just (sfEmail form))
    renderBanner
      Warning
      "Address previously bounced"
      "This email address was previously marked undeliverable by our mail provider. Email us at contact@kpbj.fm to resubscribe."

--------------------------------------------------------------------------------

-- | Core subscription business logic.
--
-- Inserts via @ON CONFLICT DO NOTHING@. Conflicts and successful inserts both
-- yield 'SubscribeSuccess'.
action :: SubscribeForm -> ExceptT HandlerError AppM SubscribeResult
action SubscribeForm {..} = do
  mSubId <- lift $ execQueryThrow (NewsletterSubscribers.insert (NewsletterSubscribers.Insert sfEmail))
  case mSubId of
    Just subId -> do
      lift $ syncAsync (Upsert sfEmail subId)
      lift $ Log.logInfo "Newsletter subscribe: success" (Aeson.object ["email" .= display sfEmail])
      pure SubscribeSuccess
    Nothing -> do
      -- ON CONFLICT swallowed the insert. Look up the existing row to
      -- distinguish a normal duplicate (treat as success) from a
      -- 'cleaned' tombstone (surface friendly message).
      existing <- lift $ execQueryThrow (NewsletterSubscribers.getByEmail sfEmail)
      case existing >>= NewsletterSubscribers.mMailchimpStatus of
        Just "cleaned" -> do
          lift $
            Log.logInfo
              "Newsletter subscribe: blocked (cleaned tombstone)"
              (Aeson.object ["email" .= display sfEmail])
          pure SubscribeBlockedCleaned
        _ -> do
          lift $
            Log.logInfo
              "Newsletter subscribe: success (already subscribed)"
              (Aeson.object ["email" .= display sfEmail])
          pure SubscribeSuccess
