module API.User.VerifyEmailResend.Post.Route where

--------------------------------------------------------------------------------

import App.ClientIp (ClientIpHeader)
import Domain.Types.EmailAddress (EmailAddress)
import Effects.Turnstile (WithCaptcha)
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)
import Web.FormUrlEncoded qualified as Form

--------------------------------------------------------------------------------

-- | "POST /user/verify-email/resend"
--
-- Route for resending the verification email.
-- This is an HTMX endpoint that returns a success/error message fragment.
type Route =
  "user"
    :> "verify-email"
    :> "resend"
    :> ClientIpHeader
    :> Servant.ReqBody '[Servant.FormUrlEncoded] (WithCaptcha ResendForm)
    :> Servant.Post '[HTML] (Lucid.Html ())

-- | Form data for resending verification email.
newtype ResendForm = ResendForm
  { rfEmail :: EmailAddress
  }
  deriving stock (Show, Eq)

instance Form.FromForm ResendForm where
  fromForm form = do
    email <- Form.parseUnique "email" form
    pure ResendForm {rfEmail = email}
