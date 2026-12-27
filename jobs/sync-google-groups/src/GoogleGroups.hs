module GoogleGroups
  ( -- * Types
    GoogleGroupsConfig (..),
    GroupMember (..),
    MemberId (..),
    MemberRef (..),
    GroupMemberRole (..),
    Role (..),
    settableRole,
    roleText,
    GoogleGroupsError (..),
    displayError,

    -- * Session
    AccessToken,
    acquireToken,

    -- * API
    listGroupMembers,
    addGroupMember,
    setMemberRole,
    removeGroupMember,

    -- * Parsing and URLs
    parseMembersResponse,
    memberUrl,
  )
where

--------------------------------------------------------------------------------

import Control.Exception (try)
import Control.Monad (unless)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.Maybe (maybeToList)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Text.Encoding qualified as Text
import Domain.Types.EmailAddress (EmailAddress, mkEmailAddress)
import Google.ServiceAccount (AccessToken, ServiceAccount (..), TokenError, authorize, displayTokenError)
import Google.ServiceAccount qualified as ServiceAccount
import Network.HTTP.Client qualified as HTTPClient
import Network.HTTP.Simple qualified as HTTP
import Network.HTTP.Types.Status qualified as HTTP

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | Configuration for Google Groups API access.
data GoogleGroupsConfig = GoogleGroupsConfig
  { ggSaEmail :: Text,
    ggSaKey :: Text,
    ggDelegatedUser :: Text
  }

-- | Role of a member within a Google Group.
data GroupMemberRole
  = RoleOwner
  | RoleManager
  | RoleMember
  | RoleUnknown Text
  deriving stock (Show, Eq)

-- | A role that the sync can give to a member. The sync never gives OWNER.
-- 'Manager' is greater than 'Member', so 'max' picks the stronger role.
data Role = Member | Manager
  deriving stock (Show, Eq, Ord, Enum, Bounded)

-- | The settable role of a member, or 'Nothing' for OWNER and unknown roles.
settableRole :: GroupMemberRole -> Maybe Role
settableRole = \case
  RoleMember -> Just Member
  RoleManager -> Just Manager
  _ -> Nothing

-- | The name of a role in the Directory API.
roleText :: Role -> Text
roleText = \case
  Member -> "MEMBER"
  Manager -> "MANAGER"

-- | The unique ID that the Directory API gives to a member of a group.
newtype MemberId = MemberId {getMemberId :: Text}
  deriving stock (Show, Eq, Ord)

-- | A member that is in a group now. A write to the member uses the ID as
-- the @memberKey@, because the Directory API does not find every member by
-- its email. It answers 404 for an email that is not the primary email of
-- the account of the member. The email is for the output.
data MemberRef = MemberRef
  { mrId :: MemberId,
    mrEmail :: EmailAddress
  }
  deriving stock (Show, Eq)

-- | A member of a Google Group.
data GroupMember = GroupMember
  { gmId :: MemberId,
    gmEmail :: EmailAddress,
    gmRole :: GroupMemberRole,
    gmType :: Text,
    gmStatus :: Text
  }
  deriving stock (Show, Eq)

-- | Error that can occur while interacting with Google Groups.
data GoogleGroupsError
  = TokenFailed TokenError
  | MembersApiHttpError HTTP.HttpException
  | MembersApiHttpStatus Int
  | MembersApiParseFailed
  | AddMemberHttpError HTTP.HttpException
  | AddMemberHttpStatus Int EmailAddress
  | SetRoleHttpError HTTP.HttpException
  | SetRoleHttpStatus Int EmailAddress
  | RemoveMemberHttpError HTTP.HttpException
  | RemoveMemberHttpStatus Int EmailAddress
  deriving stock (Show)

-- | Render an error as user-facing text.
displayError :: GoogleGroupsError -> Text
displayError = \case
  TokenFailed err -> displayTokenError err
  MembersApiHttpError _err -> "Members API HTTP error."
  MembersApiHttpStatus code -> [i|Members API error: HTTP #{code}.|]
  MembersApiParseFailed -> "Failed to parse members response."
  AddMemberHttpError _err -> "Add member HTTP error."
  AddMemberHttpStatus code email -> [i|Add member #{display email}: HTTP #{code}.|]
  SetRoleHttpError _err -> "Set role HTTP error."
  SetRoleHttpStatus code email -> [i|Set role #{display email}: HTTP #{code}.|]
  RemoveMemberHttpError _err -> "Remove member HTTP error."
  RemoveMemberHttpStatus code email -> [i|Remove member #{display email}: HTTP #{code}.|]

-- | Catch 'HTTP.HttpException' and wrap it with the given constructor.
tryHttp :: (HTTP.HttpException -> GoogleGroupsError) -> IO a -> ExceptT GoogleGroupsError IO a
tryHttp wrapErr action = ExceptT $ first wrapErr <$> try @HTTP.HttpException action

--------------------------------------------------------------------------------
-- Public API
--------------------------------------------------------------------------------

-- | Acquire an OAuth2 access token for Google Admin SDK.
acquireToken :: GoogleGroupsConfig -> IO (Either GoogleGroupsError AccessToken)
acquireToken GoogleGroupsConfig {..} =
  first TokenFailed <$> ServiceAccount.acquireToken (ServiceAccount ggSaEmail ggSaKey) directoryScopes (Just ggDelegatedUser)

-- | Google Admin SDK scopes, separated by a space: group member management,
-- and read access to the users of the Workspace. The domain-wide delegation
-- of the service account in the Admin console must list both scopes, or the
-- token request fails.
directoryScopes :: Text
directoryScopes =
  "https://www.googleapis.com/auth/admin.directory.group.member https://www.googleapis.com/auth/admin.directory.user.readonly"

-- | List all members of a Google Group. The first list has the email text of
-- each member whose email is not a valid address. The sync cannot match such
-- a member to an account, so it leaves the member alone.
listGroupMembers :: AccessToken -> Text -> IO (Either GoogleGroupsError ([Text], [GroupMember]))
listGroupMembers token groupEmail =
  runExceptT $
    partitionEithers <$> fetchAllMembers token groupEmail

-- | Add an email address to a Google Group with the given role.
addGroupMember :: AccessToken -> Text -> EmailAddress -> Role -> IO (Either GoogleGroupsError ())
addGroupMember token groupEmail memberEmail role = runExceptT $ do
  let url = [i|https://admin.googleapis.com/admin/directory/v1/groups/#{groupEmail}/members|] :: String
      body =
        Aeson.object
          [ "email" .= display memberEmail,
            "role" .= roleText role
          ]
  response <-
    tryHttp AddMemberHttpError $ do
      request <- HTTP.parseRequest url
      let req =
            HTTP.setRequestResponseTimeout (HTTPClient.responseTimeoutMicro 10_000_000) $
              HTTP.setRequestMethod "POST" $
                authorize token $
                  HTTP.addRequestHeader "Content-Type" "application/json" $
                    HTTP.setRequestBodyJSON body request
      HTTP.httpNoBody req
  let status = HTTP.getResponseStatus response
  unless (HTTP.statusIsSuccessful status) $
    throwE (AddMemberHttpStatus (HTTP.statusCode status) memberEmail)

-- | Change the role of a member of a Google Group.
setMemberRole :: AccessToken -> Text -> MemberRef -> Role -> IO (Either GoogleGroupsError ())
setMemberRole token groupEmail MemberRef {..} role = runExceptT $ do
  let url = memberUrl groupEmail mrId
  response <-
    tryHttp SetRoleHttpError $ do
      request <- HTTP.parseRequest url
      let req =
            HTTP.setRequestResponseTimeout (HTTPClient.responseTimeoutMicro 10_000_000) $
              HTTP.setRequestMethod "PATCH" $
                authorize token $
                  HTTP.setRequestBodyJSON (Aeson.object ["role" .= roleText role]) request
      HTTP.httpNoBody req
  let status = HTTP.getResponseStatus response
  unless (HTTP.statusIsSuccessful status) $
    throwE (SetRoleHttpStatus (HTTP.statusCode status) mrEmail)

-- | Remove a member from a Google Group.
removeGroupMember :: AccessToken -> Text -> MemberRef -> IO (Either GoogleGroupsError ())
removeGroupMember token groupEmail MemberRef {..} = runExceptT $ do
  let url = memberUrl groupEmail mrId
  response <-
    tryHttp RemoveMemberHttpError $ do
      request <- HTTP.parseRequest url
      let req =
            HTTP.setRequestResponseTimeout (HTTPClient.responseTimeoutMicro 10_000_000) $
              HTTP.setRequestMethod "DELETE" $
                authorize token request
      HTTP.httpNoBody req
  let status = HTTP.getResponseStatus response
  unless (HTTP.statusIsSuccessful status) $
    throwE (RemoveMemberHttpStatus (HTTP.statusCode status) mrEmail)

--------------------------------------------------------------------------------
-- Google Directory API
--------------------------------------------------------------------------------

-- | The URL of one member of a group, with the ID of the member as the
-- @memberKey@.
memberUrl ::
  -- | The email of the group
  Text ->
  MemberId ->
  String
memberUrl groupEmail (MemberId memberId) =
  [i|https://admin.googleapis.com/admin/directory/v1/groups/#{groupEmail}/members/#{memberId}|]

-- | Fetch all members of a group, following pagination.
fetchAllMembers :: AccessToken -> Text -> ExceptT GoogleGroupsError IO [Either Text GroupMember]
fetchAllMembers token groupEmail = go Nothing []
  where
    go mPageToken acc = do
      (members, mNextToken) <- fetchMembersPage token groupEmail mPageToken
      let allMembers = acc <> members
      case mNextToken of
        Nothing -> pure allMembers
        Just nextToken -> go (Just nextToken) allMembers

-- | Fetch a single page of group members.
fetchMembersPage :: AccessToken -> Text -> Maybe Text -> ExceptT GoogleGroupsError IO ([Either Text GroupMember], Maybe Text)
fetchMembersPage token groupEmail mPageToken = do
  let baseUrl = [i|https://admin.googleapis.com/admin/directory/v1/groups/#{groupEmail}/members|] :: String
      queryParams =
        ("maxResults", Just "200") : maybeToList (fmap (\pt -> ("pageToken", Just (Text.encodeUtf8 pt))) mPageToken)
  response <-
    tryHttp MembersApiHttpError $ do
      request <- HTTP.parseRequest baseUrl
      let req =
            HTTP.setRequestResponseTimeout (HTTPClient.responseTimeoutMicro 10_000_000) $
              authorize token $
                HTTP.setRequestQueryString queryParams request
      HTTP.httpJSON req
  let status = HTTP.getResponseStatus response
  unless (HTTP.statusIsSuccessful status) $
    throwE (MembersApiHttpStatus $ HTTP.statusCode status)
  case parseMaybe (parseMembersResponse . HTTP.getResponseBody) response of
    Nothing -> throwE MembersApiParseFailed
    Just result -> pure result

-- | Parse the members list response from Google Directory API. A member
-- whose email is not a valid address is a 'Left' with the text of the email.
parseMembersResponse :: Aeson.Value -> Parser ([Either Text GroupMember], Maybe Text)
parseMembersResponse = Aeson.withObject "MembersResponse" $ \o -> do
  members <-
    o .:? "members" >>= \case
      Nothing -> pure []
      Just arr -> mapM parseMember arr
  nextPageToken <- o .:? "nextPageToken"
  pure (members, nextPageToken)

-- | Parse a single group member from the API response. An email that is not
-- a valid address gives a 'Left' with its text. A missing field fails the
-- parser.
parseMember :: Aeson.Value -> Parser (Either Text GroupMember)
parseMember = Aeson.withObject "Member" $ \o -> do
  memberId <- MemberId <$> o .: "id"
  emailText <- o .: "email"
  role <- o .: "role" >>= parseRole
  memberType <- o .: "type"
  status <-
    o .:? "status" >>= \case
      Nothing -> pure "UNKNOWN"
      Just s -> pure s
  pure $ case mkEmailAddress emailText of
    Left _ -> Left emailText
    Right email ->
      Right
        GroupMember
          { gmId = memberId,
            gmEmail = email,
            gmRole = role,
            gmType = memberType,
            gmStatus = status
          }

-- | Parse a member role string.
parseRole :: Text -> Parser GroupMemberRole
parseRole = \case
  "OWNER" -> pure RoleOwner
  "MANAGER" -> pure RoleManager
  "MEMBER" -> pure RoleMember
  other -> pure (RoleUnknown other)
