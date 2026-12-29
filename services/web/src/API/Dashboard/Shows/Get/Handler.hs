{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Get.Handler (handler, action, ShowListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types (Routes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Domain.Types.Filter (Filter (..))
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.Search (Search (..))
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the shows list page.
data ShowListViewData = ShowListViewData
  { slvUserMetadata :: UserMetadata.Model,
    slvPage :: Page Shows.ShowWithHostInfo,
    slvQueryFilter :: Maybe Text,
    slvStatusFilter :: Maybe Shows.Status,
    slvDeletedView :: Bool,
    slvIsAdmin :: Bool
  }

-- | Business logic: pagination setup, fetch shows.
action ::
  UserMetadata.Model ->
  Maybe PageNumber ->
  Maybe (Filter Text) ->
  Maybe (Filter Shows.Status) ->
  Bool ->
  ExceptT HandlerError AppM ShowListViewData
action userMetadata maybePage queryFilterParam statusFilterParam deletedView = do
  -- 1. Set up pagination and filters
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page
      statusFilter = getFilter =<< statusFilterParam
      queryFilter = getFilter =<< queryFilterParam

  -- 2. Check if user is admin (for delete button visibility)
  let isAdmin = UserMetadata.isAdmin userMetadata.mUserRole

  -- 3. Fetch shows for main content
  allShowsResult <- getShowResults limit offset queryFilter statusFilter deletedView

  pure
    ShowListViewData
      { slvUserMetadata = userMetadata,
        slvPage = paginate pageSize page allShowsResult,
        slvQueryFilter = queryFilter,
        slvStatusFilter = statusFilter,
        slvDeletedView = deletedView,
        slvIsAdmin = isAdmin
      }

handler ::
  Maybe PageNumber ->
  Maybe (Filter Text) ->
  Maybe (Filter Shows.Status) ->
  Bool ->
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage queryFilterParam statusFilterParam deletedView (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Shows list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata maybePage queryFilterParam statusFilterParam deletedView
    if isAppendRequest hxRequest vd.slvPage.pageNumber
      then pure $ itemsFragment vd.slvIsAdmin vd.slvDeletedView vd.slvPage vd.slvQueryFilter vd.slvStatusFilter
      else do
        let showsTemplate = template vd.slvIsAdmin vd.slvDeletedView vd.slvPage vd.slvQueryFilter vd.slvStatusFilter
        lift $ renderDashboardPage hxRequest mFlash vd.slvUserMetadata NoShow NavShows showsTemplate

getShowResults ::
  Limit ->
  Offset ->
  Maybe Text ->
  Maybe Shows.Status ->
  Bool ->
  ExceptT HandlerError AppM [Shows.ShowWithHostInfo]
getShowResults limit offset queryFilter statusFilter deletedView =
  fromRightM throwDatabaseError $
    if deletedView
      then execQuery (Shows.getDeletedShowsWithHostInfo limit offset)
      else case (queryFilter, statusFilter) of
        (Just query, _) ->
          execQuery (Shows.searchShowsWithHostInfo (Search query) limit offset)
        (Nothing, Just status) ->
          execQuery (Shows.getShowsByStatusWithHostInfo status limit offset)
        (Nothing, Nothing) ->
          execQuery (Shows.getAllShowsWithHostInfo limit offset)
