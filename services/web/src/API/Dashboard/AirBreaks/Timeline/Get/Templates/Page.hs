{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The day timeline view.
--
-- Every item of a Pacific day in play order, grouped by segment. Problems show
-- in a bar above the table, each with a link to its segment.
module API.Dashboard.AirBreaks.Timeline.Get.Templates.Page
  ( DayKind (..),
    TimelineView (..),
    template,
    dayNav,
  )
where

--------------------------------------------------------------------------------

import API.Links
  ( dashboardAnnouncementsLinks,
    dashboardEphemeralUploadsLinks,
    dashboardPromosLinks,
    dashboardPsasLinks,
    dashboardShowEpisodesLinks,
    dashboardStationIdsLinks,
    dashboardTimelineLink,
    dashboardUnderwritingLinks,
  )
import API.Types
  ( DashboardAnnouncementsRoutes (..),
    DashboardEphemeralUploadsRoutes (..),
    DashboardPromosRoutes (..),
    DashboardPsasRoutes (..),
    DashboardShowEpisodesRoutes (..),
    DashboardStationIdsRoutes (..),
    DashboardUnderwritingRoutes (..),
  )
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.DashboardFrame (mainContentSwap)
import Component.SourceTypeBadge (sourceTypeBadge)
import Component.Table qualified as Table
import Component.TopBar qualified as TopBar
import Control.Monad (forM_, when)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, UTCTime, addDays, addUTCTime, defaultTimeLocale, formatTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.DayTimeline (Flag (..), Problem (..), SegmentView (..))
import Domain.Timeline (BreakTrack (..), Content (..), EphemeralCandidate (..), EpisodeCandidate (..), Item (..), Segment (..))
import Domain.Types.Timezone (formatDateLong, utcToPacific)
import Effects.Database.Tables.BreakItems qualified as BreakItems
import Effects.Database.Tables.Episodes qualified as Episodes
import Lucid qualified
import Lucid.Alpine
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Where the chosen day sits relative to today.
data DayKind = PastDay | Today | FutureDay
  deriving stock (Show, Eq)

-- | Everything the page shows.
data TimelineView = TimelineView
  { tvDay :: Day,
    tvKind :: DayKind,
    -- | The load time. Only today uses it.
    tvNow :: UTCTime,
    tvSegments :: [SegmentView],
    tvProblems :: [Problem]
  }
  deriving stock (Show, Eq)

-- | The timeline page.
template :: TimelineView -> Dashboard.Page
template view = Dashboard.page (Dashboard.TopBar (dayNav view) mempty) $ do
  Lucid.div_ [class_ $ base ["flex", "flex-col", Tokens.gap4, Tokens.mb8]] $ do
    renderProblems view.tvProblems
    renderTable view

--------------------------------------------------------------------------------
-- Day navigation

-- | The day navigation, for the top bar.
dayNav :: TimelineView -> Lucid.Html ()
dayNav view = do
  dayLink (addDays (-1) day) [i|< #{shortDay (addDays (-1) day)}|]
  TopBar.label (Lucid.toHtml (formatDateLong day))
  dayLink (addDays 1 day) [i|#{shortDay (addDays 1 day)} >|]
  TopBar.filters [i|/#{timelineUri Nothing}|] $
    TopBar.date "day" "Day" (dayParam day)
  when (view.tvKind == Today) $
    -- The link scrolls by script and adds no entry to the browser
    -- history. A back step from a @#now@ entry loads the page again.
    TopBar.buttonWith
      ( Button.pageLink "#now"
          . Button.with [Lucid.onclick_ "document.getElementById('now').scrollIntoView(); return false;"]
      )
      "Now"
  where
    day = view.tvDay

dayLink :: Day -> Text -> Lucid.Html ()
dayLink day label = TopBar.button [i|/#{uri}|] (Lucid.toHtml label)
  where
    uri = timelineUri (Just (dayParam day))

timelineUri :: Maybe Text -> Links.URI
timelineUri = Links.linkURI . dashboardTimelineLink

dayParam :: Day -> Text
dayParam = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"

-- | A day as @Fri Nov 13@.
shortDay :: Day -> Text
shortDay = Text.pack . formatTime defaultTimeLocale "%a %b %d"

--------------------------------------------------------------------------------
-- Problems

renderProblems :: [Problem] -> Lucid.Html ()
renderProblems [] = mempty
renderProblems ps =
  Card.section Card.Detail ["border-2", Tokens.errorBorder, "flex", "flex-wrap", "items-center", "gap-x-6", "gap-y-2", Tokens.textSm] $ do
    Badge.badge Badge.Regular Badge.Error (Lucid.toHtml (problemCount (length ps)))
    forM_ ps $ \p ->
      Lucid.a_ [Lucid.href_ ("#" <> segmentAnchor p.problemSegmentStart), class_ $ base ["underline"]] $
        Lucid.toHtml (problemText p)
  where
    problemCount :: Int -> Text
    problemCount 1 = "1 Problem"
    problemCount n = [i|#{n} Problems|]

-- | The problem bar line of a problem.
problemText :: Problem -> Text
problemText p = case p.problemFlag of
  NoPlayableEpisode window mRerun ->
    Text.unwords [clockTime window.swStart, showTitle window, "has no playable episode"]
      <> maybe "" (\episode -> [i|: a rerun of episode #{ecEpisodeNumber episode} airs|]) mRerun
  LongFiller seconds ->
    Text.unwords
      [ clockTime p.problemSegmentStart,
        maybe "unscheduled hour" (.swShowTitle) p.problemSlot,
        "runs",
        Text.pack (show (minutes seconds)),
        "min of filler"
      ]
  DroppedSlot window mAiring ->
    Text.unwords [clockTime window.swStart, showTitle window, "does not air"]
      <> maybe "" (\airing -> ": it overlaps " <> showTitle airing) mAiring

-- | The show title of a slot window, as it is written.
showTitle :: Episodes.SlotWindow -> Text
showTitle window = window.swShowTitle

--------------------------------------------------------------------------------
-- The table

renderTable :: TimelineView -> Lucid.Html ()
renderTable view
  | null view.tvSegments =
      Card.card Card.EmptyState [] $
        Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] "Nothing is scheduled for this day."
  | otherwise =
      Lucid.div_
        [ xData_ "{}",
          xInit_ "$nextTick(() => document.getElementById('now')?.scrollIntoView({block: 'center'}))"
        ]
        $ Card.section Card.TablePanel []
        $ Table.renderTableWithBodyId
          "timeline-table-body"
          Table.TableConfig
            { Table.headers = [Table.ColumnHeader heading Table.AlignLeft | heading <- ["Start", "Length", "Type", "Title", "Cue"]],
              Table.wrapperClass = "overflow-x-auto",
              Table.tableClass = "w-full"
            }
        $ forM_ view.tvSegments (renderSegment view)

renderSegment :: TimelineView -> SegmentView -> Lucid.Html ()
renderSegment view sv = do
  -- The head of the segment: the time range in muted text, the title of the
  -- show, and a badge for each flag.
  Table.groupRow (segmentAnchor segment.segStart) 5 $
    Lucid.div_ [class_ $ base ["flex", "flex-wrap", "items-center", Tokens.gap3]] $ do
      Lucid.span_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, "font-normal"]] $
        Lucid.toHtml (clockTime segment.segStart <> " – " <> clockTime segment.segEnd)
      Lucid.span_ $ Lucid.toHtml (maybe "Unscheduled" showTitle sv.svSlot)
      forM_ sv.svFlags $ \flag ->
        Badge.badge Badge.Compact Badge.Error (Lucid.toHtml (flagText flag))
  forM_ (fillerRuns segment.segItems) $ \case
    Single item -> renderItem view sv item
    FillerRun first rest -> do
      renderItem view sv first
      when (any (isCurrentItem view) rest) nowMarker
      Lucid.tr_ [class_ $ base (Tokens.errorBg : Table.compactRowClasses)] $ do
        Lucid.td_ [class_ $ base cellClasses] (Lucid.toHtml (clockTimeSeconds (itemPlannedStart (NonEmpty.head rest))))
        Lucid.td_ [Lucid.colspan_ "4", class_ $ base (Tokens.errorText : cellClasses)] $
          Lucid.toHtml ([i|… #{length rest} more filler items, #{duration (sum (fmap itemSeconds rest))} in all|] :: Text)
  where
    segment = sv.svSegment

-- | The flag text on a segment row.
flagText :: Flag -> Text
flagText = \case
  NoPlayableEpisode _ Nothing -> "No Playable Episode"
  NoPlayableEpisode _ (Just _) -> "No New Episode · Rerun"
  LongFiller seconds -> [i|#{minutes seconds} Min Filler|]
  DroppedSlot window _ -> showTitle window <> " Does Not Air"

renderItem :: TimelineView -> SegmentView -> Item -> Lucid.Html ()
renderItem view sv item = do
  when isCurrent nowMarker
  Lucid.tr_ [class_ $ base rowClasses] $ do
    Lucid.td_ [class_ $ base cellClasses] $
      Lucid.toHtml (clockTimeSeconds (itemPlannedStart item))
    Lucid.td_ [class_ $ base cellClasses] $ Lucid.toHtml (duration (itemSeconds item))
    Lucid.td_ [class_ $ base cellClasses] $ sourceTypeBadge sourceType
    Lucid.td_ [class_ $ base ["w-full", "whitespace-normal", Tokens.px4, Tokens.py2, Tokens.textSm]] $ do
      case itemLink sv (itemContent item) of
        -- The title is bold, as the main column of the other tables is. The
        -- link opens the page of the item inside the dashboard frame.
        Just uri ->
          Lucid.a_
            ( [Lucid.href_ [i|/#{uri}|], class_ $ base [Tokens.fontBold, "hover:underline"]]
                <> mainContentSwap uri
            )
            (Lucid.toHtml title)
        Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted]] (Lucid.toHtml title)
      when isCurrent $
        Lucid.span_ [class_ $ base ["ml-2"]] $
          Badge.badge Badge.Compact Badge.Warning "On Air"
    Lucid.td_ [class_ $ base (Tokens.fgMuted : cellClasses)] $ Lucid.toHtml (cueText item)
  where
    (sourceType, title) = describe (itemContent item)
    isCurrent = isCurrentItem view item
    isProblem = case itemContent item of
      FillerContent -> any isLongFiller sv.svFlags
      EphemeralContent _ -> any isOnlyFill sv.svFlags
      _ -> False
    -- The tint of a row with a status comes first, then the line and the
    -- hover background of every row.
    rowClasses =
      [Tokens.warningBg | isCurrent]
        <> [Tokens.errorBg | isProblem, not isCurrent]
        <> Table.compactRowClasses

-- | The row that marks the current time.
nowMarker :: Lucid.Html ()
nowMarker =
  Lucid.tr_ [Lucid.id_ "now"] $
    Lucid.td_ [Lucid.colspan_ "5", class_ $ base ["p-0", "border-t-2", Tokens.warningBorder]] mempty

-- | True when the item is on air now.
isCurrentItem :: TimelineView -> Item -> Bool
isCurrentItem view item =
  view.tvKind == Today && itemStart item <= view.tvNow && view.tvNow < itemEnd item

-- | The instant the item stops.
itemEnd :: Item -> UTCTime
itemEnd item = addUTCTime (fromIntegral (itemSeconds item)) (itemStart item)

isLongFiller :: Flag -> Bool
isLongFiller = \case
  LongFiller _ -> True
  _ -> False

-- | True when the slot has no episode and no rerun, so it airs only fill.
-- The fill after a rerun is the same fill that follows a short episode, so
-- it is not a problem.
isOnlyFill :: Flag -> Bool
isOnlyFill = \case
  NoPlayableEpisode _ Nothing -> True
  _ -> False

cellClasses :: [Text]
cellClasses = Table.compactCellClasses

-- | The source type and the title of an item, as @/api/playout/now@ names
-- them. The title of a rerun also has the episode number, so staff see which
-- episode airs again.
describe :: Content -> (Text, Text)
describe = \case
  EpisodeContent episode -> ("episode", ecShowTitle episode)
  RerunContent episode -> ("rerun", [i|#{ecShowTitle episode} - Episode #{ecEpisodeNumber episode}|])
  EphemeralContent upload -> ("ephemeral", ecdTitle upload)
  BreakContent track -> (btSourceType track, btTitle track)
  FillerContent -> ("filler", "KPBJ filler")

-- | The edit page of an item, when it has one.
itemLink :: SegmentView -> Content -> Maybe Links.URI
itemLink sv = \case
  EpisodeContent _ -> do
    window <- sv.svSlot
    episode <- window.swEpisode
    pure (Links.linkURI (dashboardShowEpisodesLinks.detail window.swShowSlug episode.seEpisodeNumber))
  RerunContent episode ->
    Just (Links.linkURI (dashboardShowEpisodesLinks.detail (ecShowSlug episode) (ecEpisodeNumber episode)))
  EphemeralContent upload ->
    Just (Links.linkURI (dashboardEphemeralUploadsLinks.editGet (ecdId upload)))
  BreakContent track -> case btSourceType track of
    "psa" -> Links.linkURI . dashboardPsasLinks.editGet <$> breakItemId
    "announcement" -> Links.linkURI . dashboardAnnouncementsLinks.editGet <$> breakItemId
    "underwriting" -> Links.linkURI . dashboardUnderwritingLinks.editGet <$> breakItemId
    "show_promo" -> Just (Links.linkURI (dashboardPromosLinks.list Nothing))
    "station_id" -> Just (Links.linkURI (dashboardStationIdsLinks.list Nothing))
    _ -> Nothing
    where
      breakItemId = BreakItems.Id <$> btBreakItemId track
  FillerContent -> Nothing

-- | The cue column. At build time every cue in is 0, so only a cut item has
-- something to show. A filler item always has a cue out, so it shows none.
cueText :: Item -> Text
cueText item = case (itemContent item, itemCueOut item) of
  (FillerContent, _) -> ""
  (_, Just cueOut) -> [i|cut at #{duration cueOut}|]
  (_, Nothing) -> ""

--------------------------------------------------------------------------------
-- Filler runs

-- | A row group of the table.
data Row
  = Single Item
  | -- | Two or more filler items in a row. The first shows in full, the rest
    -- as one summary row.
    FillerRun Item (NonEmpty Item)

-- | Group consecutive filler items, so an empty hour takes two rows.
fillerRuns :: [Item] -> [Row]
fillerRuns = \case
  [] -> []
  item : rest
    | isFiller item ->
        let (more, after) = span isFiller rest
         in maybe (Single item) (FillerRun item) (NonEmpty.nonEmpty more) : fillerRuns after
    | otherwise -> Single item : fillerRuns rest
  where
    isFiller i' = case itemContent i' of
      FillerContent -> True
      _ -> False

--------------------------------------------------------------------------------
-- Formatting

-- | The anchor id of a segment row.
segmentAnchor :: UTCTime -> Text
segmentAnchor start = [i|segment-#{posixSeconds}|]
  where
    posixSeconds = floor (utcTimeToPOSIXSeconds start) :: Int64

-- | A Pacific time as @1:00 PM@.
clockTime :: UTCTime -> Text
clockTime = Text.strip . Text.pack . formatTime defaultTimeLocale "%l:%M %p" . utcToPacific

-- | A Pacific time with seconds, as @1:00:00 PM@.
clockTimeSeconds :: UTCTime -> Text
clockTimeSeconds = Text.strip . Text.pack . formatTime defaultTimeLocale "%l:%M:%S %p" . utcToPacific

-- | A length as @m:ss@, or @h:mm:ss@ from one hour up.
duration :: Int64 -> Text
duration seconds
  | h > 0 = [i|#{h}:#{pad m}:#{pad s}|]
  | otherwise = [i|#{m}:#{pad s}|]
  where
    (h, rest) = seconds `divMod` 3600
    (m, s) = rest `divMod` 60
    pad n = if n < 10 then "0" <> Text.pack (show n) else Text.pack (show n)

-- | Whole minutes, rounded down.
minutes :: Int64 -> Int64
minutes seconds = seconds `div` 60
