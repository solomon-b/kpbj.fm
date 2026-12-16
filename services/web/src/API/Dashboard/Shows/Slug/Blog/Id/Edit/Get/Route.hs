module API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import App.Flash (ReadFlash)
import Domain.Types.HxRequest (HxRequest)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/shows/:show_slug/blog/:post_id/edit"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "blog"
    :> Servant.Capture "post_id" ShowBlogPosts.Id
    :> "edit"
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())
