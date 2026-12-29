{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Episodes.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Get.Templates.EpisodeRow (renderEpisodeTableRow)
import API.Links (dashboardShowEpisodesLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import App.Pagination (pager)
import Component.Card qualified as Card
import Component.Pager (Pager)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    renderIndexTable,
    renderTableFragment,
  )
import Component.TopBar qualified as TopBar
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import OrphanInstances.TimeOfDay (formatTimeOfDay)
import Rel8 (Result)
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Episodes dashboard template: the summary and the new episode button for
-- the top bar, and the episodes table.
template ::
  UserMetadata.Model ->
  Shows.Model ->
  Page Episodes.Model ->
  [ShowSchedule.ScheduleTemplate Result] ->
  Maybe ShowSchedule.UpcomingShowDate ->
  Dashboard.Page
template userMeta showModel page schedules nextShow =
  Dashboard.page
    ( Dashboard.TopBar
        (renderSummary userMeta (pageItems page) schedules nextShow)
        (renderNewEpisodeButton showModel)
    )
    (renderEpisodesSection userMeta showModel page)

-- | The response to a scroll request: the episode rows of one page, then the
-- sentinel row or the end row.
itemsFragment :: UserMetadata.Model -> Shows.Model -> Page Episodes.Model -> Lucid.Html ()
itemsFragment userMeta showModel page =
  renderTableFragment
    (length episodesHeaders)
    (episodesPager showModel page)
    (episodeRows userMeta showModel page)

-- | The button that opens the new episode form.
renderNewEpisodeButton :: Shows.Model -> Lucid.Html ()
renderNewEpisodeButton showModel =
  let uploadUrl = Links.linkURI $ dashboardShowEpisodesLinks.newGet showModel.slug
   in TopBar.action [i|/#{uploadUrl}|] "New Episode"

-- | The schedule of the show, its next air date, and the episode count.
renderSummary ::
  UserMetadata.Model ->
  [Episodes.Model] ->
  [ShowSchedule.ScheduleTemplate Result] ->
  Maybe ShowSchedule.UpcomingShowDate ->
  Lucid.Html ()
renderSummary userMeta episodes schedules nextShow =
  TopBar.summary (scheduleItems <> [Lucid.toHtml $ show (length episodes) <> " episodes"])
  where
    -- Schedule info (only for hosts, not admins)
    scheduleItems :: [Lucid.Html ()]
    scheduleItems
      | UserMetadata.isAdmin userMeta.mUserRole = []
      | otherwise = scheduleInfo schedules : foldMap (pure . nextAirDate) nextShow

    nextAirDate :: ShowSchedule.UpcomingShowDate -> Lucid.Html ()
    nextAirDate upcoming =
      Lucid.toHtml $ "Next: " <> formatTime defaultTimeLocale "%b %d" (ShowSchedule.usdShowDate upcoming)

scheduleInfo :: [ShowSchedule.ScheduleTemplate Result] -> Lucid.Html ()
scheduleInfo [] = "Not scheduled"
scheduleInfo (firstSchedule : rest) =
  let dayNames = map (display . ShowSchedule.stDayOfWeek) (firstSchedule : rest)
      dayText = Text.intercalate ", " dayNames
      timeRange = formatTimeOfDay firstSchedule.stStartTime <> "-" <> formatTimeOfDay firstSchedule.stEndTime
   in Lucid.toHtml $ dayText <> " " <> timeRange

-- | Episodes table section
renderEpisodesSection :: UserMetadata.Model -> Shows.Model -> Page Episodes.Model -> Lucid.Html ()
renderEpisodesSection userMeta showModel page = do
  Card.section Card.TablePanel [] $
    case pageItems page of
      [] ->
        renderEmptyState
      _ ->
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "episodes-table-body",
              itcHeaders = episodesHeaders,
              itcPager = Just (episodesPager showModel page)
            }
          (episodeRows userMeta showModel page)

-- | The column headers of the episodes table.
episodesHeaders :: [ColumnHeader]
episodesHeaders =
  [ ColumnHeader "EPISODE" AlignLeft,
    ColumnHeader "SCHEDULED" AlignLeft,
    ColumnHeader "STATUS" AlignLeft,
    ColumnHeader "ACTIONS" AlignRight
  ]

-- | The rows of the episodes on the page.
episodeRows :: UserMetadata.Model -> Shows.Model -> Page Episodes.Model -> Lucid.Html ()
episodeRows userMeta showModel = mapM_ (renderEpisodeTableRow userMeta showModel)

-- | The pager of the episodes list. Each page link keeps the show.
episodesPager :: Shows.Model -> Page a -> Pager
episodesPager showModel =
  pager $ \number ->
    dashboardShowEpisodesLinks.list showModel.slug (Just number)

-- | Empty state when no episodes exist
renderEmptyState :: Lucid.Html ()
renderEmptyState =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] "No episodes uploaded yet."
    Lucid.p_ [class_ $ base [Tokens.fgMuted, "mt-2"]] "Use 'New Episode' to upload your first episode."
