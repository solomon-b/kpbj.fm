module API.User.Register.Post.Route where

--------------------------------------------------------------------------------

import App.ClientIp (ClientIpHeader)
import App.FormField (checkboxField, emailField)
import Data.Aeson (FromJSON, ToJSON)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Data.Password.Argon2 (Argon2, Password, PasswordHash, mkPassword)
import Data.Text (Text)
import Data.Text.Display (Display)
import Data.Text.Display.Generic (RecordInstance (..))
import Deriving.Aeson qualified as Deriving
import Domain.Types.DisplayName (DisplayName)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.FullName (FullName)
import Effects.Turnstile (WithCaptcha)
import GHC.Generics (Generic)
import OrphanInstances.OneRow ()
import OrphanInstances.Password ()
import OrphanInstances.Servant ()
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)
import Web.FormUrlEncoded qualified as FormUrlEncoded

--------------------------------------------------------------------------------

data Register = Register
  { urEmail :: EmailAddress,
    urPassword :: Password,
    -- | The second entry of the password. A form with no such field gives an
    -- empty value, which is not the same as a valid password.
    urConfirmPassword :: Password,
    urDisplayName :: DisplayName,
    urFullName :: FullName,
    -- | The visitor asked for the newsletter.
    urNewsletter :: Bool,
    -- | The visitor agreed to the Terms of Service and the Privacy Policy.
    urTerms :: Bool
  }
  deriving stock (Generic)
  deriving (Display) via (RecordInstance Register)
  deriving
    (FromJSON, ToJSON)
    via Deriving.CustomJSON '[Deriving.FieldLabelModifier '[Deriving.StripPrefix "ur", Deriving.CamelToSnake]] Register

instance FormUrlEncoded.FromForm Register where
  fromForm f =
    Register
      <$> (FormUrlEncoded.parseUnique "email" f >>= emailField)
      <*> fmap mkPassword (FormUrlEncoded.parseUnique "password" f)
      <*> fmap (mkPassword . fromMaybe "") (FormUrlEncoded.parseMaybe "confirmPassword" f)
      <*> FormUrlEncoded.parseUnique "displayName" f
      <*> FormUrlEncoded.parseUnique "fullName" f
      <*> pure (checkbox "newsletter")
      <*> pure (checkbox "terms")
    where
      checkbox :: Text -> Bool
      checkbox name = checkboxField (fromRight Nothing (FormUrlEncoded.parseMaybe name f))

data RegisterParsed = RegisterParsed
  { urpEmail :: EmailAddress,
    urpPassword :: PasswordHash Argon2,
    urpDisplayName :: DisplayName,
    urpFullName :: FullName
  }

--------------------------------------------------------------------------------

-- | "POST /user/register"
type Route =
  "user"
    :> "register"
    :> Servant.RemoteHost
    :> Servant.Header "User-Agent" Text
    :> ClientIpHeader
    :> Servant.ReqBody '[Servant.FormUrlEncoded] (WithCaptcha Register)
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "Set-Cookie" Text, Servant.Header "HX-Redirect" Text] Servant.NoContent)
