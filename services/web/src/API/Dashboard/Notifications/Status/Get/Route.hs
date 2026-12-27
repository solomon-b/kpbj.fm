module API.Dashboard.Notifications.Status.Get.Route where

--------------------------------------------------------------------------------

import Data.Text (Text)
import Domain.Types.Cookie (Cookie)
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/notifications/status"
--
-- The unread count and the floats. The notification link in the top bar of
-- the dashboard requests it on a timer.
--
-- The route has no role gate, on purpose. The gate answers an expired session
-- with @HX-Redirect@, and a timer request must not send the user to the login
-- page. The handler reads the session itself. When no user with the effective
-- role @Host@ or above has the session, the answer has no body and the header
-- @HX-Reswap: none@, so HTMX changes nothing.
--
-- The handler only reads the session, so the request does not extend it. The
-- sessions of KPBJ have no idle timeout (see @roleAuthHandler@).
type Route =
  "dashboard"
    :> "notifications"
    :> "status"
    :> Servant.Header "Cookie" Cookie
    :> Servant.Get '[HTML] (Servant.Headers '[Servant.Header "HX-Reswap" Text] (Lucid.Html ()))
