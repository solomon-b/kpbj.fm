module API.User.VerifyEmailSent.Get.Handler where

--------------------------------------------------------------------------------

import API.User.VerifyEmailSent.Get.Templates.Page qualified as Page
import App.Common (renderUnauthTemplate)
import App.Monad (AppM)
import Component.Flash (FlashMessage)
import Data.Text (Text)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.HxRequest (HxRequest (..))
import Effects.Turnstile qualified as Turnstile
import Lucid qualified

--------------------------------------------------------------------------------

handler ::
  Maybe FlashMessage ->
  Maybe Text ->
  Maybe EmailAddress ->
  AppM (Lucid.Html ())
handler mFlash hxRequest mEmail = do
  mSiteKey <- Turnstile.siteKey
  let hxReq = if hxRequest == Just "true" then IsHxRequest else IsNotHxRequest
      content = Page.template mSiteKey mEmail
  renderUnauthTemplate hxReq mFlash content
