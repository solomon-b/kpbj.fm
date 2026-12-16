module API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import App.Flash (ReadFlash)
import Data.Text (Text)
import Domain.Types.HxRequest (HxRequest)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/shows/:show_slug/episodes/:episode_number/edit"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "episodes"
    :> Servant.Capture "episode_number" Episodes.EpisodeNumber
    :> "edit"
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Servant.Headers '[Servant.Header "HX-Redirect" Text] (Lucid.Html ()))
