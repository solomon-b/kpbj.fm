module API.Dashboard.Notifications.Id.Close.Post.Route where

--------------------------------------------------------------------------------

import Data.Text (Text)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "POST /dashboard/notifications/:notificationId/close"
--
-- Close the float of one notification. The notification stays unread. The
-- response has no body. The float removes itself.
type Route =
  "dashboard"
    :> "notifications"
    :> Servant.Capture "notificationId" Notifications.Id
    :> "close"
    :> RequireRole "cookie-auth" 'Host
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
