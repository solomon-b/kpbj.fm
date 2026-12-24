module API.Invite.Token.Post.Route where

--------------------------------------------------------------------------------

import App.ClientIp (ClientIpHeader)
import App.FormField (checkboxField, emailField)
import Data.Bifunctor (first)
import Data.Either (fromRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.Cookie (Cookie)
import Domain.Types.EmailAddress (EmailAddress)
import Effects.Database.Tables.HostInvitation qualified as HostInvitation
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Multipart
  ( FileData,
    FromMultipart (..),
    Mem,
    MultipartForm,
    fdFileName,
    lookupFile,
    lookupInput,
  )
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | Form data for the invite onboarding flow.
--
-- Combines account creation fields with initial show setup fields.
data InviteOnboardingForm = InviteOnboardingForm
  { iofFullName :: Text,
    iofEmail :: EmailAddress,
    iofDisplayName :: Text,
    iofPassword :: Text,
    -- | The second entry of the password. A form with no such field gives an
    -- empty value, which is not the same as a valid password.
    iofConfirmPassword :: Text,
    -- | The visitor asked for the newsletter.
    iofNewsletter :: Bool,
    -- | The visitor agreed to the Terms of Service and the Privacy Policy.
    iofTerms :: Bool,
    iofShowTitle :: Text,
    iofShowDescription :: Text,
    iofShowTags :: Maybe Text,
    iofShowLogo :: Maybe (FileData Mem)
  }
  deriving (Show)

instance FromMultipart Mem InviteOnboardingForm where
  fromMultipart multipartData =
    InviteOnboardingForm
      <$> lookupInput "full_name" multipartData
      <*> (lookupInput "email" multipartData >>= first Text.unpack . emailField)
      <*> lookupInput "display_name" multipartData
      <*> lookupInput "password" multipartData
      <*> pure (fromRight "" (lookupInput "confirm_password" multipartData))
      <*> pure (checkbox "newsletter")
      <*> pure (checkbox "terms")
      <*> lookupInput "show_title" multipartData
      <*> pure (fromRight "" (lookupInput "show_description" multipartData))
      <*> pure (either (const Nothing) (emptyToNothing . Just) (lookupInput "show_tags" multipartData))
      <*> pure (either (const Nothing) (fileDataToNothing . Just) (lookupFile "show_logo" multipartData))
    where
      checkbox :: Text -> Bool
      checkbox name = checkboxField (either (const Nothing) Just (lookupInput name multipartData))

      emptyToNothing :: Maybe Text -> Maybe Text
      emptyToNothing (Just "") = Nothing
      emptyToNothing (Just t) | Text.null (Text.strip t) = Nothing
      emptyToNothing x = x

      fileDataToNothing :: Maybe (FileData Mem) -> Maybe (FileData Mem)
      fileDataToNothing (Just fileData)
        | Text.null (fdFileName fileData) = Nothing
        | otherwise = Just fileData
      fileDataToNothing Nothing = Nothing

--------------------------------------------------------------------------------

-- | "POST /invite/:token"
type Route =
  "invite"
    :> Servant.Capture "token" HostInvitation.Token
    :> Servant.Header "Cookie" Cookie
    :> Servant.RemoteHost
    :> Servant.Header "User-Agent" Text
    :> ClientIpHeader
    :> MultipartForm Mem InviteOnboardingForm
    :> Servant.Post
         '[HTML]
         ( Servant.Headers
             '[Servant.Header "Set-Cookie" Text, Servant.Header "HX-Redirect" Text]
             (Lucid.Html ())
         )
