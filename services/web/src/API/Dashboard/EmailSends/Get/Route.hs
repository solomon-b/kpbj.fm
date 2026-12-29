module API.Dashboard.EmailSends.Get.Route where

--------------------------------------------------------------------------------

import App.Flash (ReadFlash)
import Data.Text (Text)
import Domain.Types.HxRequest (HxRequest)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Lucid qualified
import Servant ((:>))
import Servant qualified
import Servant.Auth.Roles (RequireRole)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "GET /dashboard/email-sends"
type Route =
  "dashboard"
    :> "email-sends"
    :> RequireRole "cookie-auth" 'Admin
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.QueryParam "label" Text
    :> Servant.QueryParam "status" Text
    :> Servant.QueryParam "search" Text
    :> Servant.QueryParam "page" PageNumber
    :> Servant.Get '[HTML] (Lucid.Html ())
