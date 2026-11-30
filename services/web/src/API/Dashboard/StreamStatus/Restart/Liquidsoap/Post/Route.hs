module API.Dashboard.StreamStatus.Restart.Liquidsoap.Post.Route where

--------------------------------------------------------------------------------

import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "POST /dashboard/stream-status/restart/liquidsoap"
type Route =
  "dashboard"
    :> "stream-status"
    :> "restart"
    :> "liquidsoap"
    :> RequireRole "cookie-auth" 'Admin
    :> Servant.Post '[HTML] (Lucid.Html ())
