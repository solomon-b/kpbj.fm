module API.Dashboard.Notifications.Id.Get.Route where

--------------------------------------------------------------------------------

import App.Flash (ReadFlash)
import Domain.Types.HxRequest (HxRequest)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/notifications/:notificationId"
--
-- Open a notification. A staff message shows its detail page. Another kind
-- sends the browser to the page of the event.
type Route =
  "dashboard"
    :> "notifications"
    :> Servant.Capture "notificationId" Notifications.Id
    :> RequireRole "cookie-auth" 'Host
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())
