module API.User.ForgotPassword.Post.Route where

--------------------------------------------------------------------------------

import App.ClientIp (ClientIpHeader)
import App.Flash (ReadFlash)
import App.FormField (emailField)
import Data.Text (Text)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.HxRequest (HxRequest)
import Effects.Turnstile (WithCaptcha)
import GHC.Generics (Generic)
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)
import Web.FormUrlEncoded (FromForm (..))
import Web.FormUrlEncoded qualified as FormUrlEncoded

--------------------------------------------------------------------------------

-- | Form data for forgot password request
newtype ForgotPasswordForm = ForgotPasswordForm
  { fpfEmail :: EmailAddress
  }
  deriving stock (Generic, Show)

instance FromForm ForgotPasswordForm where
  fromForm f =
    ForgotPasswordForm
      <$> (FormUrlEncoded.parseUnique "email" f >>= emailField)

--------------------------------------------------------------------------------

-- | "POST /user/forgot-password"
type Route =
  "user"
    :> "forgot-password"
    :> Servant.RemoteHost
    :> Servant.Header "User-Agent" Text
    :> ClientIpHeader
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.ReqBody '[Servant.FormUrlEncoded] (WithCaptcha ForgotPasswordForm)
    :> Servant.Post '[HTML] (Lucid.Html ())
