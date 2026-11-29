{-# LANGUAGE QuasiQuotes #-}

-- | The missing episodes page.
--
-- The first table has the slots that open soon with no episode. The second
-- table has the hosts who missed a slot not long ago. The two tables show the
-- last slots of a record as a strip of marks, so a host in the first table
-- with a bad strip needs attention first.
module API.Dashboard.MissingEpisodes.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardShowsLinks, dashboardUsersLinks)
import API.Types
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.Table (ColumnAlign (..), ColumnHeader (..), TableConfig (..), clickableCellAttrs, renderTableWithBodyId, rowAttrs)
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (Day, UTCTime, addDays, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Attendance
  ( HostRecord (..),
    Tally (..),
    airsSoon,
    countdown,
    hasMiss,
    hasRecentMiss,
    hostRecords,
    lastMissed,
    notStarted,
    recentSlots,
    recentWindow,
    showRecords,
    tallySlot,
    upcomingStart,
  )
import Domain.Types.Timezone (pacificDay, utcToPacific)
import Effects.Database.Tables.ShowSchedule (PastSlot (..), PastSlotHost (..), ShowMissingEpisode (..), SlotOutcome (..))
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Lucid.Alpine
import OrphanInstances.TimeOfDay (formatTimeOfDay)
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Missing episodes page template.
template ::
  -- | The current time
  UTCTime ->
  -- | The slots of the next 7 days with no episode
  [ShowMissingEpisode] ->
  -- | Each finished slot in the air record
  [PastSlot] ->
  Lucid.Html ()
template now missingEpisodes pastSlots = do
  renderUpcoming now (showRecords pastSlots) (notStarted now missingEpisodes)
  renderHosts (filter hasMiss (hostRecords pastSlots))
  renderRecordNote pastSlots

--------------------------------------------------------------------------------
-- Upcoming slots

-- | The slots that open soon with no episode. A button shows the slots of
-- the full 7 days.
renderUpcoming ::
  -- | The current time
  UTCTime ->
  -- | The record of each show
  Map Shows.Id (NonEmpty PastSlot) ->
  -- | The slots with no episode that are not open yet, in air order
  [ShowMissingEpisode] ->
  Lucid.Html ()
renderUpcoming now records upcoming =
  Card.section Card.TablePanel [Tokens.mb8] $
    Lucid.div_ [xData_ "{ all: false }"] $ do
      panelTitle "AIRS IN THE NEXT 48 HOURS WITH NO EPISODE" "NEXT 7 DAYS WITH NO EPISODE"
      panelNote $
        "These slots open soon and the host did not upload an episode yet. The squares show the last "
          <> display recentWindow
          <> " slots of the show. "
          <> stripNote
      if null upcoming
        then emptyLine [] "Each slot of the next 7 days has an episode."
        else do
          unless (any (airsSoon now) upcoming) $
            emptyLine [xShow_ "!all"] "Each slot of the next 48 hours has an episode."
          Lucid.div_ (if any (airsSoon now) upcoming then [] else [xShow_ "all", xCloak_]) $
            renderTableWithBodyId
              "missing-episodes-table-body"
              TableConfig
                { headers =
                    [ ColumnHeader "Airs" AlignLeft,
                      ColumnHeader "Show" AlignLeft,
                      ColumnHeader "Host(s)" AlignLeft,
                      ColumnHeader stripHeader AlignLeft
                    ],
                  wrapperClass = "overflow-x-auto",
                  tableClass = "w-full"
                }
              (mapM_ (renderUpcomingRow now records) upcoming)
          unless (all (airsSoon now) upcoming) $
            toggleButton "Show all upcoming" "Show the next 48 hours"

renderUpcomingRow ::
  -- | The current time
  UTCTime ->
  -- | The record of each show
  Map Shows.Id (NonEmpty PastSlot) ->
  ShowMissingEpisode ->
  Lucid.Html ()
renderUpcomingRow now records sme =
  let showDetailUri = Links.linkURI $ dashboardShowsLinks.detail sme.smeShowId sme.smeShowSlug Nothing
      rowId = "missing-" <> display sme.smeShowId <> "-" <> Text.pack (formatTime defaultTimeLocale "%Y%m%d" sme.smeShowDate)
   in Lucid.tr_ (rowAttrs rowId <> laterRowAttrs (airsSoon now sme)) $ do
        cell $ do
          Lucid.toHtml (airsLabel (pacificDay now) sme)
          Lucid.span_ [class_ $ base [Tokens.fgMuted]] $
            Lucid.toHtml (", " <> countdown now (upcomingStart sme))
        Lucid.td_ (clickableCellAttrs [i|/#{showDetailUri}|]) $
          Lucid.span_ [class_ $ base [Tokens.fontBold]] $
            Lucid.toHtml sme.smeShowTitle
        cell $ Lucid.toHtml sme.smeHostNames
        cell $ case Map.lookup sme.smeShowId records of
          Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted]] "No record"
          Just record -> renderStrip (recentSlots record)

-- | The day and the time that a slot opens, for example "Today 8:00 PM".
airsLabel ::
  -- | The current day, in Pacific
  Day ->
  ShowMissingEpisode ->
  Text
airsLabel today sme = dayLabel <> " " <> Text.strip (formatTimeOfDay sme.smeStartTime)
  where
    dayLabel :: Text
    dayLabel
      | sme.smeShowDate == today = "Today"
      | sme.smeShowDate == addDays 1 today = "Tomorrow"
      | otherwise = Text.pack (formatTime defaultTimeLocale "%a, %b %d" sme.smeShowDate)

--------------------------------------------------------------------------------
-- Hosts

-- | The hosts with a miss in the recent part of their record. A button shows
-- each host with a miss.
renderHosts ::
  -- | The records with one missed slot or more, in the order of 'hostRecords'
  [HostRecord] ->
  Lucid.Html ()
renderHosts hosts =
  Card.section Card.TablePanel [Tokens.mb4] $
    Lucid.div_ [xData_ "{ all: false }"] $ do
      panelTitle
        ("HOSTS WITH A MISS IN THEIR LAST " <> display recentWindow <> " SLOTS")
        "HOSTS WITH A MISS"
      panelNote $
        "Each row is one host on one show. The squares show the last "
          <> display recentWindow
          <> " slots of that host on the show. "
          <> stripNote
          <> " The host with the longest current run of misses is first."
      if null hosts
        then emptyLine [] "No host missed a slot."
        else do
          unless (any hasRecentMiss hosts) $
            emptyLine [xShow_ "!all"] ("No host missed one of their last " <> display recentWindow <> " slots.")
          Lucid.div_ (if any hasRecentMiss hosts then [] else [xShow_ "all", xCloak_]) $
            renderTableWithBodyId
              "missed-episodes-hosts-table-body"
              TableConfig
                { headers =
                    [ ColumnHeader "Host" AlignLeft,
                      ColumnHeader "Show" AlignLeft,
                      ColumnHeader stripHeader AlignLeft,
                      ColumnHeader "Missed" AlignLeft,
                      ColumnHeader "Last missed" AlignLeft,
                      ColumnHeader "All time" AlignLeft
                    ],
                  wrapperClass = "overflow-x-auto",
                  tableClass = "w-full"
                }
              (mapM_ renderHostRow hosts)
          unless (all hasRecentMiss hosts) $
            toggleButton "Show all hosts" "Show recent misses"

renderHostRow :: HostRecord -> Lucid.Html ()
renderHostRow record =
  let newest = NonEmpty.head record.hrSlots
      recent = recentSlots record.hrSlots
      userDetailUri = Links.linkURI $ dashboardUsersLinks.detail record.hrHost.pshUserId
      showDetailUri = Links.linkURI $ dashboardShowsLinks.detail newest.psShowId newest.psShowSlug Nothing
      rowId = "missed-host-" <> display record.hrHost.pshUserId <> "-" <> display newest.psShowId
   in Lucid.tr_ (rowAttrs rowId <> laterRowAttrs (hasRecentMiss record)) $ do
        Lucid.td_ (clickableCellAttrs [i|/#{userDetailUri}|]) $
          Lucid.span_ [class_ $ base [Tokens.fontBold]] $
            Lucid.toHtml (display record.hrHost.pshDisplayName)
        Lucid.td_ (clickableCellAttrs [i|/#{showDetailUri}|]) $
          Lucid.span_ [class_ $ base [Tokens.textSm]] $
            Lucid.toHtml newest.psShowTitle
        cell $ renderStrip recent
        cell $ Lucid.toHtml (missedOfTotal (foldMap tallySlot recent))
        cell $ foldMap (Lucid.toHtml . slotDate "%a, %b %d") (lastMissed record.hrSlots)
        cell $ Lucid.toHtml (missedOfTotal (foldMap tallySlot record.hrSlots))

-- | Where the air record starts, and what a miss is.
renderRecordNote :: [PastSlot] -> Lucid.Html ()
renderRecordNote pastSlots =
  Lucid.p_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb8]] $ do
    forM_ (NonEmpty.nonEmpty pastSlots) $ \slots ->
      Lucid.toHtml ("The air record starts on " <> slotDate "%b %d, %Y" (NonEmpty.last slots) <> ". ")
    "A slot is missed when no new episode of the show aired in it."

--------------------------------------------------------------------------------
-- Strip

-- | The header of a strip column, for example "Last 6 (old → new)".
stripHeader :: Text
stripHeader = "Last " <> display recentWindow <> " (old → new)"

-- | One square for each slot, with the newest slot on the right. A solid
-- square is a slot that an episode filled. A hollow square is a missed slot.
renderStrip ::
  -- | The slots, newest first
  [PastSlot] ->
  Lucid.Html ()
renderStrip slots =
  Lucid.span_
    [ class_ $ base ["whitespace-nowrap"],
      Lucid.role_ "img",
      Lucid.term "aria-label" (missedOfTotal (foldMap tallySlot slots) <> " slots missed")
    ]
    $ do
      -- A short record gets empty marks on the left, so the newest marks of
      -- all rows are in one column.
      forM_ (drop (length slots) [1 .. recentWindow]) $ \_ ->
        Lucid.span_ [class_ $ base markShape] mempty
      forM_ (reverse slots) $ \slot -> case slot.psOutcome of
        Aired -> mark ["bg-current"] ("Aired " <> slotDate "%a, %b %d" slot)
        Missed -> mark [] ("Missed " <> slotDate "%a, %b %d" slot)
  where
    markShape :: [Text]
    markShape = ["inline-block", "w-3", "h-3", "mr-1", "align-middle"]

    -- The border has the foreground color of the theme. A solid square adds
    -- a fill of the same color.
    markBorder :: [Text]
    markBorder = [Tokens.border2, Tokens.fgPrimary, "border-current"]

    mark :: [Text] -> Text -> Lucid.Html ()
    mark look title =
      Lucid.span_ [class_ $ base (look <> markBorder <> markShape), Lucid.title_ title] mempty

--------------------------------------------------------------------------------

-- | The Pacific date that a slot opens, in the given format.
slotDate :: String -> PastSlot -> Text
slotDate format = Text.pack . formatTime defaultTimeLocale format . utcToPacific . (.psStart)

-- | A tally in words, for example "3 of 6".
missedOfTotal :: Tally -> Text
missedOfTotal tally = display tally.tMissed <> " of " <> display tally.tTotal

-- | The title of a panel. The second title is on screen when the panel shows
-- all of its rows.
panelTitle :: Text -> Text -> Lucid.Html ()
panelTitle title titleAll =
  Lucid.h2_ [class_ $ base [Tokens.p4, Tokens.textLg, Tokens.fontBold]] $ do
    Lucid.span_ [xShow_ "!all"] (Lucid.toHtml title)
    Lucid.span_ [xShow_ "all", xCloak_] (Lucid.toHtml titleAll)

-- | The text below the title of a panel that tells the reader what the table
-- shows.
panelNote :: Text -> Lucid.Html ()
panelNote = Lucid.p_ [class_ $ base [Tokens.px4, "pb-4",Tokens.textSm, Tokens.fgMuted]] . Lucid.toHtml

-- | How to read a strip, for the note of a panel.
stripNote :: Text
stripNote = "A solid square is a slot with a new episode. A hollow square is a missed slot."

-- | The button that shows or hides the rows of 'laterRowAttrs'.
toggleButton :: Text -> Text -> Lucid.Html ()
toggleButton labelMore labelLess =
  Lucid.div_ [class_ $ base [Tokens.p4]] $
    Button.render (Button.defaults & Button.secondary & Button.small & Button.with [xOnClick_ "all = !all"]) $ do
      Lucid.span_ [xShow_ "!all"] (Lucid.toHtml labelMore)
      Lucid.span_ [xShow_ "all", xCloak_] (Lucid.toHtml labelLess)

-- | The attributes of a row that the panel hides until the toggle is on.
laterRowAttrs ::
  -- | The row is always on screen
  Bool ->
  [Lucid.Attributes]
laterRowAttrs alwaysShown
  | alwaysShown = []
  | otherwise = [xShow_ "all", xCloak_]

emptyLine :: [Lucid.Attributes] -> Text -> Lucid.Html ()
emptyLine attrs = Lucid.p_ (class_ (base [Tokens.p4, Tokens.textSm, Tokens.fgMuted]) : attrs) . Lucid.toHtml

cell :: Lucid.Html () -> Lucid.Html ()
cell = Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]]
