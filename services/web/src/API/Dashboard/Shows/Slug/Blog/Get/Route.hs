module API.Dashboard.Shows.Slug.Blog.Get.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import App.Flash (ReadFlash)
import Domain.Types.HxRequest (HxRequest)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/shows/:show_slug/blog"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "blog"
    :> Servant.QueryParam "page" PageNumber
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())
