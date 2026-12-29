{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.AirBreaks.StationIds.Get.Handler (handler, action, StationIdsViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.AirBreaks.StationIds.Get.Templates.Page (itemsFragment, template)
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
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Has qualified as Has
import Data.Maybe (fromMaybe)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.StationIds qualified as StationIds
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Maybe PageNumber ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Station IDs list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata maybePage
    if isAppendRequest hxRequest vd.sivPage.pageNumber
      then pure $ itemsFragment vd.sivBackend vd.sivPage
      else do
        let stationIdsTemplate = template vd.sivBackend vd.sivPage vd.sivUserMetadata
        lift $ renderDashboardPage hxRequest mFlash vd.sivUserMetadata NoShow NavStationIds stationIdsTemplate

--------------------------------------------------------------------------------

-- | All data needed to render the station IDs list page.
data StationIdsViewData = StationIdsViewData
  { sivUserMetadata :: UserMetadata.Model,
    sivBackend :: StorageBackend,
    sivPage :: Page StationIds.StationIdWithCreator
  }

-- | Business logic: pagination and station ID fetching.
action ::
  UserMetadata.Model ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM StationIdsViewData
action userMetadata maybePage = do
  -- 1. Get storage backend for building media URLs
  backend <- asks (Has.getter @StorageBackend)

  -- 2. Set up pagination
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page

  -- 3. Fetch station IDs (the limit is one more than the page size)
  allStationIds <- fetchStationIds limit offset

  pure
    StationIdsViewData
      { sivUserMetadata = userMetadata,
        sivBackend = backend,
        sivPage = paginate pageSize page allStationIds
      }

fetchStationIds :: Limit -> Offset -> ExceptT HandlerError AppM [StationIds.StationIdWithCreator]
fetchStationIds limit offset =
  fromRightM throwDatabaseError $
    execQuery (StationIds.getAllStationIds limit offset)
