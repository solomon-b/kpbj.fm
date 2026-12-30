{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Notifications.Id.Get.Handler
  ( handler,
    action,
    redirectTo,
    Opened (..),
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Get.Templates (template)
import API.Dashboard.Notifications.Id.Read.Post.Handler (readItem)
import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors)
import App.Monad (AppM)
import App.Notifications (destination)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Catch (throwM)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Text.Encoding qualified as Text.Encoding
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Item (..))
import Lucid qualified
import Servant qualified
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | What opening a notification gives.
data Opened
  = -- | A notification with no page of its own. It shows its detail page.
    OpenedMessage Item
  | -- | A notification about an event. The user acts on it at the link.
    OpenedEvent Links.Link
  deriving stock (Show)

-- | Handler for GET /dashboard/notifications/:notificationId.
handler ::
  Notifications.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler notificationId (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Notification open" (dashboardNotificationsLinks.list False Nothing) $
    action (UserMetadata.mUserId auth.raMetadata) notificationId >>= \case
      OpenedMessage item ->
        lift $ renderDashboardPage hxRequest mFlash auth.raMetadata NoShow NavNotifications (template item)
      OpenedEvent link -> lift $ seeOther link

-- | Open one notification of the user. It sets @read_at@ and @closed_at@.
action ::
  User.Id ->
  Notifications.Id ->
  ExceptT HandlerError AppM Opened
action userId notificationId = do
  item <- readItem userId notificationId
  pure $ maybe (OpenedMessage item) OpenedEvent (destination (itemNotification item))

-- | Send the browser to a page with a 303 response.
--
-- The open link is a plain link, so the browser follows the redirect itself.
-- An event kind has no page of its own here. The page of the event is where
-- the user acts on it.
seeOther :: Links.Link -> AppM a
seeOther = throwM . redirectTo

-- | The 303 response to a link. The @Location@ header holds the path of the
-- link.
redirectTo :: Links.Link -> Servant.ServerError
redirectTo link =
  Servant.err303
    { Servant.errHeaders = [("Location", Text.Encoding.encodeUtf8 (rootLink link))]
    }
