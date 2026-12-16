module API.Dashboard.Shows.Slug.Episodes.New.Get.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import App.Flash (ReadFlash)
import Domain.Types.HxRequest (HxRequest)
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/shows/:show_slug/episodes/new"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "episodes"
    :> "new"
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())
