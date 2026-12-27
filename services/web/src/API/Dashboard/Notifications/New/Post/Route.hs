module API.Dashboard.Notifications.New.Post.Route where

--------------------------------------------------------------------------------

import Data.Either (fromRight)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Servant.Multipart
  ( FromMultipart (..),
    Mem,
    MultipartForm,
    lookupInput,
  )
import Text.HTML (HTML)
import Text.Read (readMaybe)

--------------------------------------------------------------------------------

-- | The roles that the form offers: @Host@ and the roles above it. A message
-- to one role also goes to the roles above it.
messageRoles :: [UserRole]
messageRoles = [Host .. maxBound]

-- | The form of a new message. The handler validates each field.
data NewMessageForm = NewMessageForm
  { nmfTitle :: Text,
    nmfBody :: Text,
    -- | @all_hosts@, @role@, or @show@
    nmfAudience :: Text,
    -- | @Host@, @Staff@, or @Admin@, for the audience @role@
    nmfRole :: Maybe Text,
    -- | The id of a show, for the audience @show@
    nmfShowId :: Maybe Int64
  }
  deriving stock (Show)

-- | A missing field is empty. An empty or bad role or show id is 'Nothing'.
instance FromMultipart Mem NewMessageForm where
  fromMultipart multipartData =
    pure
      NewMessageForm
        { nmfTitle = input "title",
          nmfBody = input "body",
          nmfAudience = input "audience",
          nmfRole = nonEmpty (input "role"),
          nmfShowId = readMaybe . Text.unpack =<< nonEmpty (input "show_id")
        }
    where
      input :: Text -> Text
      input name = fromRight "" (lookupInput name multipartData)

      nonEmpty :: Text -> Maybe Text
      nonEmpty text = if Text.null text then Nothing else Just text

--------------------------------------------------------------------------------

-- | "POST /dashboard/notifications/new"
type Route =
  "dashboard"
    :> "notifications"
    :> "new"
    :> RequireRole "cookie-auth" 'Staff
    :> MultipartForm Mem NewMessageForm
    :> Servant.Post
         '[HTML]
         (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
