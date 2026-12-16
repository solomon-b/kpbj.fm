-- | Types and pure rules for the current show of the dashboard.
--
-- The current show is a preference of the user. It is never an access decision.
module App.Dashboard.ShowContext
  ( -- * Show Context
    ShowContext (..),
    selectorShows,

    -- * Show Section
    ShowSection (..),

    -- * Current Show Cookie
    currentShowCookieName,
    lookupCurrentShowSlug,

    -- * Choosing a Show
    pickCurrentShow,
  )
where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ManagedShow, managedIsHost, managedShow)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Domain.Types.Cookie (Cookie (..))
import Domain.Types.Slug (Slug (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Network.HTTP.Types.URI (urlDecode)
import Servant (FromHttpApiData (..), ToHttpApiData (..))
import Web.Cookie (parseCookies)

--------------------------------------------------------------------------------

-- | The relation of a dashboard page to a show.
data ShowContext
  = -- | The page is not about a show.
    NoShow
  | -- | The page is about one show. The list holds the options of the show
    -- selector, from 'selectorShows'. A handler makes this value with
    -- 'App.Dashboard.Template.forShow'.
    ForShow Shows.Model [Shows.Model]

-- | The options of the show selector, from the shows that a user may manage.
--
-- An Admin gets the active shows. Every other role gets the shows that the
-- user hosts. The options keep the order of the list.
selectorShows :: UserMetadata.UserRole -> [ManagedShow] -> [Shows.Model]
selectorShows role managedShows
  | UserMetadata.isAdmin role = filter (\showModel -> showModel.status == Shows.Active) (map managedShow managedShows)
  | otherwise = map managedShow (filter managedIsHost managedShows)

-- | A section of the dashboard that has one page for each show.
data ShowSection = SectionEpisodes | SectionPromos | SectionSettings
  deriving stock (Eq, Show, Enum, Bounded)

instance ToHttpApiData ShowSection where
  toUrlPiece :: ShowSection -> Text
  toUrlPiece = \case
    SectionEpisodes -> "episodes"
    SectionPromos -> "promos"
    SectionSettings -> "settings"

instance FromHttpApiData ShowSection where
  parseUrlPiece :: Text -> Either Text ShowSection
  parseUrlPiece = \case
    "episodes" -> Right SectionEpisodes
    "promos" -> Right SectionPromos
    "settings" -> Right SectionSettings
    other -> Left $ "Unknown dashboard section: " <> other

--------------------------------------------------------------------------------

-- | The name of the cookie that holds the slug of the current show.
currentShowCookieName :: Text
currentShowCookieName = "dashboard_show"

-- | Read the slug of the current show from the raw @Cookie@ header.
--
-- The value is percent-decoded. An empty or invalid value gives 'Nothing'.
lookupCurrentShowSlug :: Cookie -> Maybe Slug
lookupCurrentShowSlug (Cookie header) = do
  rawValue <- lookup (Text.encodeUtf8 currentShowCookieName) cookies
  decoded <- either (const Nothing) Just $ Text.decodeUtf8' (urlDecode False rawValue)
  if Text.null decoded then Nothing else Just (Slug decoded)
  where
    cookies = parseCookies (Text.encodeUtf8 header)

--------------------------------------------------------------------------------

-- | Choose the current show from the shows of a user.
--
-- Use the show that the slug names. Otherwise use the first show.
pickCurrentShow :: Maybe Slug -> [Shows.Model] -> Maybe Shows.Model
pickCurrentShow mSlug userShows = case (mSlug >>= findBySlug, userShows) of
  (Just named, _) -> Just named
  (Nothing, first : _) -> Just first
  (Nothing, []) -> Nothing
  where
    findBySlug slug = find (\s -> s.slug == slug) userShows
