module API.User.Register.Post.Route where

--------------------------------------------------------------------------------

import App.FormField (emailField)
import Data.Aeson (FromJSON, ToJSON)
import Data.Password.Argon2 (Argon2, Password, PasswordHash, mkPassword)
import Data.Text (Text)
import Data.Text.Display (Display)
import Data.Text.Display.Generic (RecordInstance (..))
import Deriving.Aeson qualified as Deriving
import Domain.Types.DisplayName (DisplayName)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.FullName (FullName)
import GHC.Generics (Generic)
import OrphanInstances.OneRow ()
import OrphanInstances.Password ()
import OrphanInstances.Servant ()
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)
import Turnstile.Types (Token (..))
import Web.FormUrlEncoded qualified as FormUrlEncoded

--------------------------------------------------------------------------------

data Register = Register
  { urEmail :: EmailAddress,
    urPassword :: Password,
    urDisplayName :: DisplayName,
    urFullName :: FullName,
    urNewsletter :: Maybe Bool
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
      <*> FormUrlEncoded.parseUnique "displayName" f
      <*> FormUrlEncoded.parseUnique "fullName" f
      <*> parseCheckbox (FormUrlEncoded.parseMaybe @Text "newsletter" f)

parseCheckbox :: Either Text (Maybe Text) -> Either Text (Maybe Bool)
parseCheckbox = \case
  Left _ -> Right Nothing
  Right (Just _) -> Right (Just True)
  Right Nothing -> Right Nothing

-- | The body of the registration form: the account fields and the token of
-- the Turnstile widget.
--
-- The token is optional here on purpose. A body with no token still decodes,
-- so the handler rejects it and reloads the page, which makes a new widget. A
-- decode failure would leave the form on the page with a used token.
data RegisterForm = RegisterForm
  { rfRegister :: Register,
    rfCaptchaToken :: Maybe Token
  }

instance FormUrlEncoded.FromForm RegisterForm where
  fromForm f =
    RegisterForm
      <$> FormUrlEncoded.fromForm f
      <*> fmap (fmap Token) (FormUrlEncoded.parseMaybe "cf-turnstile-response" f)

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
    :> Servant.Header "CF-Connecting-IP" Text
    :> Servant.ReqBody '[Servant.FormUrlEncoded] RegisterForm
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "Set-Cookie" Text, Servant.Header "HX-Redirect" Text] Servant.NoContent)
