module API.Dashboard.StreamStatus.StopStream.Post.Route where

import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

-- | @POST /dashboard/stream-status/stop-stream@ - Stop the entire stream (Liquidsoap then Icecast).
type Route =
  "dashboard"
    :> "stream-status"
    :> "stop-stream"
    :> RequireRole "cookie-auth" 'Admin
    :> Servant.Post '[HTML] (Lucid.Html ())
