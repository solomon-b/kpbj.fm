module API.Dashboard.Shows.Slug.Blog.Id.Delete.Route where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ShowGate)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "DELETE /dashboard/shows/:show_slug/blog/:post_id"
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "blog"
    :> Servant.Capture "post_id" ShowBlogPosts.Id
    :> Servant.Delete '[HTML] (Lucid.Html ())
