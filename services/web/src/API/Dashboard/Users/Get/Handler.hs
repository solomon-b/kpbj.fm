{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Users.Get.Handler (handler, action, UsersListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.Users.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.Users.Get.Templates.Page (template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Int (Int64)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Domain.Types.Filter (Filter (..))
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.UserSortBy (UserSortBy (..))
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the users list page.
data UsersListViewData = UsersListViewData
  { ulvUserMetadata :: UserMetadata.Model,
    ulvViewerId :: User.Id,
    ulvViewerRole :: UserMetadata.UserRole,
    ulvUsers :: [UserMetadata.UserWithMetadata],
    ulvPage :: Int64,
    ulvHasMore :: Bool,
    ulvQueryFilter :: Maybe Text,
    ulvRoleFilter :: Maybe UserMetadata.UserRole,
    ulvSortBy :: UserSortBy,
    ulvIsAppendRequest :: Bool
  }

-- | Business logic: pagination setup, fetch users.
action ::
  User.Model ->
  UserMetadata.Model ->
  Maybe Int64 ->
  Maybe (Filter Text) ->
  Maybe (Filter UserMetadata.UserRole) ->
  Maybe (Filter UserSortBy) ->
  HxRequest ->
  ExceptT HandlerError AppM UsersListViewData
action user userMetadata maybePage queryFilterParam roleFilterParam sortFilterParam hxRequest = do
  -- 1. Set up pagination and filters
  let page = fromMaybe 1 maybePage
      limit = 20 :: Limit
      offset = fromIntegral $ (page - 1) * fromIntegral limit :: Offset
      roleFilter = getFilter =<< roleFilterParam
      queryFilter = getFilter =<< queryFilterParam
      sortBy = fromMaybe JoinDateNewest (getFilter =<< sortFilterParam)
      isAppendRequest = hxRequest == IsHxRequest && page > 1

  -- 2. Fetch users
  allUsers <- fetchUsers limit offset queryFilter roleFilter sortBy

  -- 3. Compute pagination
  let users = take (fromIntegral limit) allUsers
      hasMore = length allUsers > fromIntegral limit

  pure
    UsersListViewData
      { ulvUserMetadata = userMetadata,
        ulvViewerId = User.mId user,
        ulvViewerRole = userMetadata.mUserRole,
        ulvUsers = users,
        ulvPage = page,
        ulvHasMore = hasMore,
        ulvQueryFilter = queryFilter,
        ulvRoleFilter = roleFilter,
        ulvSortBy = sortBy,
        ulvIsAppendRequest = isAppendRequest
      }

handler ::
  Maybe Int64 ->
  Maybe (Filter Text) ->
  Maybe (Filter UserMetadata.UserRole) ->
  Maybe (Filter UserSortBy) ->
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage queryFilterParam roleFilterParam sortFilterParam (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Users list" apiLinks.rootGet $ do
    vd <- action auth.raUser auth.raMetadata maybePage queryFilterParam roleFilterParam sortFilterParam hxRequest
    now <- liftIO getCurrentTime
    if vd.ulvIsAppendRequest
      then
        pure $ renderItemsFragment vd.ulvViewerId vd.ulvViewerRole now vd.ulvUsers vd.ulvPage vd.ulvHasMore vd.ulvQueryFilter vd.ulvRoleFilter vd.ulvSortBy
      else do
        let usersTemplate = template vd.ulvViewerId vd.ulvViewerRole now vd.ulvUsers vd.ulvPage vd.ulvHasMore vd.ulvQueryFilter vd.ulvRoleFilter vd.ulvSortBy
        lift $ renderDashboardPage hxRequest mFlash vd.ulvUserMetadata NoShow NavUsers usersTemplate

fetchUsers ::
  Limit ->
  Offset ->
  Maybe Text ->
  Maybe UserMetadata.UserRole ->
  UserSortBy ->
  ExceptT HandlerError AppM [UserMetadata.UserWithMetadata]
fetchUsers limit offset maybeQuery (maybeToList -> roles) sortBy =
  fromRightM throwDatabaseError $
    lift $ case maybeQuery of
      Just query ->
        execQuery (UserMetadata.searchUsers query roles (limit + 1) offset sortBy)
      Nothing ->
        execQuery (UserMetadata.getUsersByRole roles (limit + 1) offset sortBy)
