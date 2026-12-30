{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Notifications.ReadAll.Post.Handler
  ( handler,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Handler (renderInbox)
import API.Links (dashboardNotificationsLinks)
import API.Types (DashboardNotificationsRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Error (handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Notifications (changedEvent)
import Data.Text (Text)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Handler for POST /dashboard/notifications/read-all.
--
-- It marks every notification of the user read. The response is the first
-- page of the inbox, with no filter.
handler ::
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe HxRequest ->
  AppM (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
handler (Satisfies _ auth) (foldHxReq -> hxRequest) =
  fmap (Servant.addHeader changedEvent) $
    handleHtmlErrors "Notifications mark all read" (dashboardNotificationsLinks.list False Nothing) $ do
      fromRightM throwDatabaseError $ execQuery (Notifications.markAllRead (UserMetadata.mUserId auth.raMetadata))
      renderInbox hxRequest Nothing auth.raMetadata False
