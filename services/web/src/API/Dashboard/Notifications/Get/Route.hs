module API.Dashboard.Notifications.Get.Route where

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

-- | "GET /dashboard/notifications"
--
-- The inbox. The @unread@ flag shows only the unread notifications. The
-- @before@ cursor is the id of the last row of the page before. Infinite
-- scroll uses it to load the next page.
type Route =
  "dashboard"
    :> "notifications"
    :> RequireRole "cookie-auth" 'Host
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.QueryFlag "unread"
    :> Servant.QueryParam "before" Notifications.Id
    :> Servant.Get '[HTML] (Lucid.Html ())
