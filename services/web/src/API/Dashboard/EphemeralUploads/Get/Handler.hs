{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.EphemeralUploads.Get.Handler (handler, action, UploadListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.EphemeralUploads.Get.Templates.Page (itemsFragment, template)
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
import Data.Has (getter)
import Data.Maybe (fromMaybe)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.EphemeralUploads qualified as EphemeralUploads
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the ephemeral uploads list page.
data UploadListViewData = UploadListViewData
  { ulvUserMetadata :: UserMetadata.Model,
    ulvBackend :: StorageBackend,
    ulvIsStaffOrAdmin :: Bool,
    ulvPage :: Page EphemeralUploads.EphemeralUploadWithCreator
  }

-- | Business logic: pagination setup and upload fetching.
action ::
  UserMetadata.Model ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM UploadListViewData
action userMetadata maybePage = do
  -- 1. Get storage backend
  backend <- asks getter

  -- 2. Set up pagination
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page

  -- 3. Fetch ephemeral uploads (staff/admin see flagged uploads too)
  let isStaffOrAdmin = UserMetadata.isStaffOrHigher userMetadata.mUserRole
  allEphemeralUploads <- fetchEphemeralUploads isStaffOrAdmin limit offset

  pure
    UploadListViewData
      { ulvUserMetadata = userMetadata,
        ulvBackend = backend,
        ulvIsStaffOrAdmin = isStaffOrAdmin,
        ulvPage = paginate pageSize page allEphemeralUploads
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Maybe PageNumber ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Ephemeral uploads list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata maybePage
    if isAppendRequest hxRequest vd.ulvPage.pageNumber
      then pure $ itemsFragment vd.ulvBackend vd.ulvIsStaffOrAdmin vd.ulvPage
      else do
        let ephemeralUploadsTemplate = template vd.ulvBackend vd.ulvPage vd.ulvUserMetadata
        lift $ renderDashboardPage hxRequest mFlash vd.ulvUserMetadata NoShow NavEphemeralUploads ephemeralUploadsTemplate

fetchEphemeralUploads :: Bool -> Limit -> Offset -> ExceptT HandlerError AppM [EphemeralUploads.EphemeralUploadWithCreator]
fetchEphemeralUploads includeFlagged limit offset =
  fromRightM throwDatabaseError $
    execQuery (EphemeralUploads.getAllEphemeralUploads includeFlagged limit offset)
