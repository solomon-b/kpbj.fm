module API.Dashboard.Shows.Slug.Promos.New.Post.Route where

--------------------------------------------------------------------------------

import API.Dashboard.AirBreaks.BreakItems.Form (BreakItemForm)
import App.Auth.ShowGate (ShowGate)
import Data.Text (Text)
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Servant ((:>))
import Servant qualified
import Servant.Multipart (Mem, MultipartForm)
import Text.HTML (HTML)

--------------------------------------------------------------------------------

-- | "POST /dashboard/shows/:show_slug/promos/new"
--
-- The promo form is the break item form. It leaves the underwriter empty.
type Route =
  "dashboard"
    :> "shows"
    :> ShowGate 'Host
    :> "promos"
    :> "new"
    :> MultipartForm Mem BreakItemForm
    :> Servant.Post '[HTML] (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
