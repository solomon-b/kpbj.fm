module API.Dashboard.Notifications.Id.Read.Post.Route where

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

-- | "POST /dashboard/notifications/:notificationId/read"
--
-- Mark one notification read. The response is the new row of the inbox and
-- the new summary.
type Route =
  "dashboard"
    :> "notifications"
    :> Servant.Capture "notificationId" Notifications.Id
    :> "read"
    :> RequireRole "cookie-auth" 'Host
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
