{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Users.Get.Handler (handler, action, UsersListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.Users.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Domain.Types.Filter (Filter (..))
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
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
    ulvPage :: Page UserMetadata.UserWithMetadata,
    ulvQueryFilter :: Maybe Text,
    ulvRoleFilter :: Maybe UserMetadata.UserRole,
    ulvSortBy :: UserSortBy
  }

-- | Business logic: pagination setup, fetch users.
action ::
  User.Model ->
  UserMetadata.Model ->
  Maybe PageNumber ->
  Maybe (Filter Text) ->
  Maybe (Filter UserMetadata.UserRole) ->
  Maybe (Filter UserSortBy) ->
  ExceptT HandlerError AppM UsersListViewData
action user userMetadata maybePage queryFilterParam roleFilterParam sortFilterParam = do
  -- 1. Set up pagination and filters
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page
      roleFilter = getFilter =<< roleFilterParam
      queryFilter = getFilter =<< queryFilterParam
      sortBy = fromMaybe JoinDateNewest (getFilter =<< sortFilterParam)

  -- 2. Fetch users
  allUsers <- fetchUsers limit offset queryFilter roleFilter sortBy

  pure
    UsersListViewData
      { ulvUserMetadata = userMetadata,
        ulvViewerId = User.mId user,
        ulvViewerRole = userMetadata.mUserRole,
        ulvPage = paginate pageSize page allUsers,
        ulvQueryFilter = queryFilter,
        ulvRoleFilter = roleFilter,
        ulvSortBy = sortBy
      }

handler ::
  Maybe PageNumber ->
  Maybe (Filter Text) ->
  Maybe (Filter UserMetadata.UserRole) ->
  Maybe (Filter UserSortBy) ->
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage queryFilterParam roleFilterParam sortFilterParam (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Users list" apiLinks.rootGet $ do
    vd <- action auth.raUser auth.raMetadata maybePage queryFilterParam roleFilterParam sortFilterParam
    now <- liftIO getCurrentTime
    if isAppendRequest hxRequest vd.ulvPage.pageNumber
      then
        pure $ itemsFragment vd.ulvViewerId vd.ulvViewerRole now vd.ulvPage vd.ulvQueryFilter vd.ulvRoleFilter vd.ulvSortBy
      else do
        let usersTemplate = template vd.ulvViewerId vd.ulvViewerRole now vd.ulvPage vd.ulvQueryFilter vd.ulvRoleFilter vd.ulvSortBy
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
        execQuery (UserMetadata.searchUsers query roles limit offset sortBy)
      Nothing ->
        execQuery (UserMetadata.getUsersByRole roles limit offset sortBy)
