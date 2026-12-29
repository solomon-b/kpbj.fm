module API.Archive.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Links (archiveLink)
import App.Pagination (pager)
import Component.Card.Episode (renderEpisodeCard)
import Component.InfiniteScroll qualified as InfiniteScroll
import Component.PageHeader (pageHeader)
import Component.Pager (Pager)
import Data.Foldable (traverse_)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified

--------------------------------------------------------------------------------

-- | Archive page: a grid of published episodes across all shows with
-- infinite scroll.
template ::
  StorageBackend ->
  Page (Episodes.Model, Shows.Model) ->
  Lucid.Html ()
template backend page = do
  pageHeader "ARCHIVE"

  Lucid.section_ [Lucid.id_ "archive-episodes-content-container", class_ $ base [Tokens.fullWidth]] $
    if null (pageItems page)
      then InfiniteScroll.emptyFeed "No Episodes Yet" "Check back soon for new episodes from the KPBJ community!"
      else InfiniteScroll.feed (archivePager page) [Lucid.id_ "archive-episodes-list", InfiniteScroll.cardGrid] (episodeCards backend page)

-- | The response to a scroll request: the episode cards of one page, then the
-- sentinel or the end marker.
itemsFragment ::
  StorageBackend ->
  Page (Episodes.Model, Shows.Model) ->
  Lucid.Html ()
itemsFragment backend page = InfiniteScroll.feedItems (archivePager page) (episodeCards backend page)

-- | The cards of the episodes on the page.
episodeCards :: StorageBackend -> Page (Episodes.Model, Shows.Model) -> Lucid.Html ()
episodeCards backend = traverse_ (\(episode, show') -> renderEpisodeCard backend True show' episode)

-- | The pager of the archive.
archivePager :: Page a -> Pager
archivePager = pager (archiveLink . Just)
