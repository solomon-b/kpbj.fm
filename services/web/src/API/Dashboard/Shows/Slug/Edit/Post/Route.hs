module API.Dashboard.Shows.Slug.Edit.Post.Route where

--------------------------------------------------------------------------------

import Data.Aeson (FromJSON, ToJSON)
import Data.Either (fromRight)
import Data.Int (Int64)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Text.Read
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata (UserRole (..))
import GHC.Generics (Generic)
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Servant.Multipart
  ( FileData,
    FromMultipart,
    Input (..),
    Mem,
    MultipartData (..),
    MultipartForm,
    fdFileName,
    fromMultipart,
    lookupFile,
    lookupInput,
  )
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | Form data for show editing
data ShowEditForm = ShowEditForm
  { sefTitle :: Text,
    sefDescription :: Text,
    sefTags :: Maybe Text, -- Comma-separated tag names
    sefLogoFile :: Maybe (FileData Mem),
    sefLogoClear :: Bool, -- True if user explicitly removed the logo
    sefStatus :: Text,
    sefHosts :: [User.Id],
    sefSchedulesJson :: Maybe Text,
    sefScheduleStartDate :: Maybe Text -- "YYYY-MM-DD" or Nothing
  }
  deriving (Show)

-- | Schedule slot info parsed from JSON form data
data ScheduleSlotInfo = ScheduleSlotInfo
  { dayOfWeek :: Text,
    weeksOfMonth :: [Int64],
    startTime :: Text,
    duration :: Int,
    replayTime :: Maybe Text
  }
  deriving stock (Show, Generic, Eq)
  deriving anyclass (FromJSON, ToJSON)

instance FromMultipart Mem ShowEditForm where
  fromMultipart multipartData =
    ShowEditForm
      <$> lookupInput "title" multipartData
      <*> pure (fromRight "" (lookupInput "description" multipartData))
      <*> pure (either (const Nothing) (emptyToNothing . Just) (lookupInput "tags" multipartData))
      <*> pure (either (const Nothing) (fileDataToNothing . Just) (lookupFile "logo_file" multipartData))
      <*> pure (parseClearFlag "logo_file_clear" multipartData)
      <*> lookupInput "status" multipartData
      <*> pure (parseHosts $ fromRight [] (lookupInputs "hosts" multipartData))
      <*> pure (either (const Nothing) (emptyToNothing . Just) (lookupInput "schedules_json" multipartData))
      <*> pure (either (const Nothing) (emptyToNothing . Just) (lookupInput "schedule_start_date" multipartData))
    where
      emptyToNothing :: Maybe Text -> Maybe Text
      emptyToNothing (Just "") = Nothing
      emptyToNothing (Just t) | Text.null (Text.strip t) = Nothing
      emptyToNothing x = x

      -- \| Convert empty filename FileData to Nothing
      fileDataToNothing :: Maybe (FileData Mem) -> Maybe (FileData Mem)
      fileDataToNothing (Just fileData)
        | Text.null (fdFileName fileData) = Nothing
        | otherwise = Just fileData
      fileDataToNothing Nothing = Nothing

      -- \| Parse a clear flag (true if the hidden input has value "true")
      parseClearFlag :: Text -> MultipartData Mem -> Bool
      parseClearFlag name mp = case lookupInput name mp of
        Right "true" -> True
        _ -> False

      parseHosts :: [Text] -> [User.Id]
      parseHosts = mapMaybe parseUserId

      parseUserId :: Text -> Maybe User.Id
      parseUserId t = case Text.Read.decimal t of
        Right (n, "") -> Just (User.Id n)
        _ -> Nothing

      -- Helper to lookup all values for a given input name (for multi-select)
      lookupInputs :: Text -> MultipartData Mem -> Either String [Text]
      lookupInputs name multipart =
        Right [iValue input | input <- inputs multipart, iName input == name]

--------------------------------------------------------------------------------

-- | "POST /dashboard/shows/:show_slug/edit"
type Route =
  "dashboard"
    :> "shows"
    :> Servant.Capture "show_slug" Slug
    :> "edit"
    :> RequireRole "cookie-auth" 'Host
    :> MultipartForm Mem ShowEditForm
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
