module API.Dashboard.Shows.Slug.Blog.Id.Delete.Route where

--------------------------------------------------------------------------------

import Domain.Types.Slug (Slug)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "DELETE /dashboard/shows/:show_slug/blog/:post_id"
type Route =
  "dashboard"
    :> "shows"
    :> Servant.Capture "show_slug" Slug
    :> "blog"
    :> Servant.Capture "post_id" ShowBlogPosts.Id
    :> RequireRole "cookie-auth" 'Host
    :> Servant.Delete '[HTML] (Lucid.Html ())
