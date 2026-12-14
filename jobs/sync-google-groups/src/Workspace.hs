-- | Read the users of the Google Workspace with the Directory API.
module Workspace
  ( -- * Types
    WorkspaceUser (..),
    WorkspaceError (..),
    displayWorkspaceError,

    -- * API
    listActiveUserEmails,

    -- * Parsing
    parseUsersResponse,
    activeEmails,
  )
where

--------------------------------------------------------------------------------

import Control.Exception (try)
import Control.Monad (unless)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Bifunctor (first)
import Data.Maybe (maybeToList)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import Google.ServiceAccount (AccessToken, authorize)
import Network.HTTP.Client qualified as HTTPClient
import Network.HTTP.Simple qualified as HTTP
import Network.HTTP.Types.Status qualified as HTTP

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | A user of the Workspace.
data WorkspaceUser = WorkspaceUser
  { wuPrimaryEmail :: Text,
    wuSuspended :: Bool,
    wuArchived :: Bool
  }
  deriving stock (Show, Eq)

-- | Error that can occur while reading Workspace users.
data WorkspaceError
  = UsersApiHttpError HTTP.HttpException
  | UsersApiHttpStatus Int
  | UsersApiParseFailed
  deriving stock (Show)

-- | Render an error as user-facing text.
displayWorkspaceError :: WorkspaceError -> Text
displayWorkspaceError = \case
  UsersApiHttpError _err -> "Users API HTTP error."
  UsersApiHttpStatus code -> [i|Users API error: HTTP #{code}.|]
  UsersApiParseFailed -> "Failed to parse users response."

--------------------------------------------------------------------------------
-- Public API
--------------------------------------------------------------------------------

-- | List the primary emails of the users of the Workspace that are not
-- suspended and not archived.
listActiveUserEmails :: AccessToken -> IO (Either WorkspaceError [Text])
listActiveUserEmails token = runExceptT $ activeEmails <$> fetchAllUsers token

-- | The primary emails of the users that are not suspended and not archived.
activeEmails :: [WorkspaceUser] -> [Text]
activeEmails users = [wuPrimaryEmail u | u <- users, not (wuSuspended u), not (wuArchived u)]

--------------------------------------------------------------------------------
-- Google Directory API
--------------------------------------------------------------------------------

-- | Fetch all users of the Workspace, following pagination.
fetchAllUsers :: AccessToken -> ExceptT WorkspaceError IO [WorkspaceUser]
fetchAllUsers token = go Nothing []
  where
    go mPageToken acc = do
      (users, mNextToken) <- fetchUsersPage token mPageToken
      let allUsers = acc <> users
      case mNextToken of
        Nothing -> pure allUsers
        Just nextToken -> go (Just nextToken) allUsers

-- | Fetch a single page of users.
fetchUsersPage :: AccessToken -> Maybe Text -> ExceptT WorkspaceError IO ([WorkspaceUser], Maybe Text)
fetchUsersPage token mPageToken = do
  let baseUrl = "https://admin.googleapis.com/admin/directory/v1/users" :: String
      queryParams =
        [("customer", Just "my_customer"), ("maxResults", Just "500")]
          <> maybeToList (fmap (\pt -> ("pageToken", Just (Text.encodeUtf8 pt))) mPageToken)
  response <-
    ExceptT $ fmap (first UsersApiHttpError) $ try @HTTP.HttpException $ do
      request <- HTTP.parseRequest baseUrl
      let req =
            HTTP.setRequestResponseTimeout (HTTPClient.responseTimeoutMicro 10_000_000) $
              authorize token $
                HTTP.setRequestQueryString queryParams request
      HTTP.httpJSON req
  let status = HTTP.getResponseStatus response
  unless (HTTP.statusIsSuccessful status) $
    throwE (UsersApiHttpStatus $ HTTP.statusCode status)
  case parseMaybe (parseUsersResponse . HTTP.getResponseBody) response of
    Nothing -> throwE UsersApiParseFailed
    Just result -> pure result

-- | Parse the users list response. A response with no @users@ key is an
-- empty page.
parseUsersResponse :: Aeson.Value -> Parser ([WorkspaceUser], Maybe Text)
parseUsersResponse = Aeson.withObject "UsersResponse" $ \o -> do
  users <- o .:? "users" .!= [] >>= mapM parseUser
  nextPageToken <- o .:? "nextPageToken"
  pure (users, nextPageToken)

-- | Parse a single user. A missing @suspended@ or @archived@ field is false.
parseUser :: Aeson.Value -> Parser WorkspaceUser
parseUser = Aeson.withObject "User" $ \o ->
  WorkspaceUser
    <$> o .: "primaryEmail"
    <*> o .:? "suspended" .!= False
    <*> o .:? "archived" .!= False
