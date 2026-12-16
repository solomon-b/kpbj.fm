module API.Dashboard.Shows.Slug.Promos.Id.Delete.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import Effects.Database.Tables.BreakItems qualified as BreakItems
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "DELETE /dashboard/shows/:show_slug/promos/:promo_id"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "promos"
    :> Servant.Capture "promo_id" BreakItems.Id
    :> Servant.Delete '[HTML] (Lucid.Html ())
