{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Notifications.New.Get.Handler (handler) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.New.Get.Templates (template)
import API.Links (dashboardNotificationsLinks)
import API.Types (DashboardNotificationsRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardNarrowTemplate)
import App.Handler.Error (handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Handler for GET /dashboard/notifications/new.
handler ::
  Satisfies 'Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "New message form" (dashboardNotificationsLinks.list False Nothing) $ do
    activeShows <- fromRightM throwDatabaseError $ execQuery Shows.getAllActiveShows
    lift $
      renderDashboardNarrowTemplate
        hxRequest
        mFlash
        auth.raMetadata
        NoShow
        NavNotifications
        (template activeShows)
