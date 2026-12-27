module API.Dashboard.Notifications.ReadAll.Post.Route where

--------------------------------------------------------------------------------

import Data.Text (Text)
import Domain.Types.HxRequest (HxRequest)
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "POST /dashboard/notifications/read-all"
--
-- Mark every notification of the user read. The response is the first page
-- of the inbox, with no filter.
type Route =
  "dashboard"
    :> "notifications"
    :> "read-all"
    :> RequireRole "cookie-auth" 'Host
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
