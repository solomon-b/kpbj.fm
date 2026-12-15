{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Episodes.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Get.Templates.EpisodeRow (renderEpisodeTableRow)
import API.Links (dashboardEpisodesLinks, dashboardShowsLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import Component.Card qualified as Card
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    PaginationConfig (..),
    renderIndexTable,
  )
import Component.TopBar qualified as TopBar
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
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
  Maybe Shows.Model ->
  [Episodes.Model] ->
  [ShowSchedule.ScheduleTemplate Result] ->
  Maybe ShowSchedule.UpcomingShowDate ->
  Int64 ->
  Bool ->
  Dashboard.Page
template userMeta selectedShow episodes schedules nextShow currentPage hasMore =
  Dashboard.page
    ( Dashboard.TopBar
        (renderSummary userMeta episodes schedules nextShow)
        (foldMap renderNewEpisodeButton selectedShow)
    )
    (renderEpisodesSection userMeta selectedShow episodes currentPage hasMore)

-- | The button that opens the new episode form.
renderNewEpisodeButton :: Shows.Model -> Lucid.Html ()
renderNewEpisodeButton showModel =
  let uploadUrl = Links.linkURI $ dashboardShowsLinks.episodeNewGet showModel.slug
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
renderEpisodesSection :: UserMetadata.Model -> Maybe Shows.Model -> [Episodes.Model] -> Int64 -> Bool -> Lucid.Html ()
renderEpisodesSection userMeta selectedShow episodes currentPage hasMore = do
  Card.section Card.TablePanel [] $
    case (episodes, selectedShow) of
      ([], _) ->
        renderEmptyState
      (_, Nothing) ->
        mempty
      (_, Just showModel) ->
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "episodes-table-body",
              itcHeaders =
                [ ColumnHeader "EPISODE" AlignLeft,
                  ColumnHeader "SCHEDULED" AlignLeft,
                  ColumnHeader "STATUS" AlignLeft,
                  ColumnHeader "ACTIONS" AlignRight
                ],
              itcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl showModel}|] else Nothing,
              itcPaginationConfig =
                Just
                  PaginationConfig
                    { pcPrevPageUrl = if currentPage > 1 then Just [i|/#{prevPageUrl showModel}|] else Nothing,
                      pcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl showModel}|] else Nothing,
                      pcCurrentPage = currentPage
                    }
            }
          (mapM_ (renderEpisodeTableRow userMeta showModel) episodes)
  where
    nextPageUrl :: Shows.Model -> Links.URI
    nextPageUrl showModel = Links.linkURI $ dashboardEpisodesLinks.list showModel.slug (Just (currentPage + 1))
    prevPageUrl :: Shows.Model -> Links.URI
    prevPageUrl showModel = Links.linkURI $ dashboardEpisodesLinks.list showModel.slug (Just (currentPage - 1))

-- | Empty state when no episodes exist
renderEmptyState :: Lucid.Html ()
renderEmptyState =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] "No episodes uploaded yet."
    Lucid.p_ [class_ $ base [Tokens.fgMuted, "mt-2"]] "Use 'New Episode' to upload your first episode."
