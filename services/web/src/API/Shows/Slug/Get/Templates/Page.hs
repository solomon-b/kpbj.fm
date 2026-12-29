{-# LANGUAGE OverloadedRecordDot #-}

module API.Shows.Slug.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Links (showsLinks)
import API.Shows.Slug.Get.Templates.ShowHeader (renderShowHeader)
import API.Types
import App.Pagination (pager)
import Component.Card.Episode (renderEpisodeCard)
import Component.InfiniteScroll qualified as InfiniteScroll
import Component.Pager (Pager)
import Data.Foldable (traverse_)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowHost qualified as ShowHost
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Rel8 (Result)

--------------------------------------------------------------------------------

-- | Show page: the header of the show, then a grid of its published episodes
-- with infinite scroll.
template ::
  StorageBackend ->
  Shows.Model ->
  Page Episodes.Model ->
  [ShowHost.ShowHostWithUser] ->
  [ShowSchedule.ScheduleTemplate Result] ->
  [ShowTags.Model] ->
  Lucid.Html ()
template backend showModel page hosts schedules tags = do
  renderShowHeader backend showModel hosts schedules tags

  Lucid.section_ [Lucid.class_ Tokens.fullWidth] $
    if null (pageItems page)
      then noEpisodes
      else InfiniteScroll.feed (showPager showModel page) [Lucid.id_ "show-episodes-list", InfiniteScroll.cardGrid] (episodeCards backend showModel page)

-- | The response to a scroll request: the episode cards of one page, then the
-- sentinel or the end marker.
itemsFragment ::
  StorageBackend ->
  Shows.Model ->
  Page Episodes.Model ->
  Lucid.Html ()
itemsFragment backend showModel page = InfiniteScroll.feedItems (showPager showModel page) (episodeCards backend showModel page)

-- | The cards of the episodes on the page.
episodeCards :: StorageBackend -> Shows.Model -> Page Episodes.Model -> Lucid.Html ()
episodeCards backend showModel = traverse_ (renderEpisodeCard backend False showModel)

-- | The pager of the episodes of one show.
showPager :: Shows.Model -> Page a -> Pager
showPager showModel = pager (showsLinks.detail showModel.slug . Just)

-- | The message for a show with no published episodes. It has a card border,
-- which 'InfiniteScroll.emptyFeed' does not have.
noEpisodes :: Lucid.Html ()
noEpisodes =
  Lucid.div_ [class_ $ base [Tokens.bgMain, Tokens.cardBorder, Tokens.p8, "text-center"]] $ do
    Lucid.h2_ [class_ $ base [Tokens.textXl, Tokens.fontBold, Tokens.mb4]] "No Episodes Yet"
    Lucid.p_ [class_ $ base [Tokens.fgMuted, Tokens.mb6]] "This show hasn't published any episodes yet. Check back soon!"
