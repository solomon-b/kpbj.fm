{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.StreamSettings.Get.Templates.Form
  ( template,
    IcecastStatus (..),
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardStreamSettingsLinks)
import API.Types (DashboardStreamSettingsRoutes (..))
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.SourceTypeBadge (sourceTypeBadge)
import Component.Table (ColumnAlign (..), ColumnHeader (..), TableConfig (..), renderTableWithBodyId)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Design (base, class_, tablet)
import Design.Tokens qualified as Tokens
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.PlaybackHistory qualified as PlaybackHistory
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Icecast status data parsed from the JSON endpoint.
data IcecastStatus = IcecastStatus
  { isTitle :: Maybe Text,
    isArtist :: Maybe Text,
    isListeners :: Maybe Integer,
    isListenerPeak :: Maybe Integer,
    isServerName :: Maybe Text,
    isServerDescription :: Maybe Text,
    isGenre :: Maybe Text,
    isBitrate :: Maybe Text,
    isStreamStart :: Maybe Text,
    isServerStart :: Maybe Text
  }
  deriving (Show, Eq)

--------------------------------------------------------------------------------

-- URL helpers
restartIcecastUrl :: Links.URI
restartIcecastUrl = Links.linkURI dashboardStreamSettingsLinks.restartIcecastPost

restartLiquidsoapUrl :: Links.URI
restartLiquidsoapUrl = Links.linkURI dashboardStreamSettingsLinks.restartLiquidsoapPost

stopStreamUrl :: Links.URI
stopStreamUrl = Links.linkURI dashboardStreamSettingsLinks.stopStreamPost

startStreamUrl :: Links.URI
startStreamUrl = Links.linkURI dashboardStreamSettingsLinks.startStreamPost

--------------------------------------------------------------------------------

-- | Stream settings page template.
--
-- Shows stream status, playback history, and container management controls.
-- Stream URLs are configured via environment variables, not editable here.
template :: Bool -> Maybe IcecastStatus -> [PlaybackHistory.Model] -> Lucid.Html ()
template icecastReachable mStatus playbackHistory = do
  -- Stream status section
  statusSection icecastReachable mStatus

  -- Playback history section
  playbackHistorySection playbackHistory

  -- Stream controls section
  streamControlSection icecastReachable

--------------------------------------------------------------------------------

-- | Stream control section for managing playback and restarting services.
streamControlSection :: Bool -> Lucid.Html ()
streamControlSection icecastReachable =
  panel $ do
    Lucid.h3_ [class_ $ base [Tokens.fontBold, Tokens.textLg, Tokens.mb2]] "STREAM CONTROLS"
    Lucid.p_
      [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb4]]
      "Restart or stop streaming services. These actions will briefly interrupt the stream."

    Lucid.div_ [class_ $ base ["flex", "flex-wrap", "gap-4"]] $ do
      -- Restart Icecast button
      Button.render
        ( Button.defaults
            & Button.tinted Button.Warning
            & Button.with
              [ hxPost_ [i|/#{restartIcecastUrl}|],
                hxSwap_ "none",
                hxConfirm_ "Are you sure you want to restart Icecast? This will disconnect all listeners for a few seconds.",
                hxDisabledElt_ "this"
              ]
        )
        "RESTART ICECAST"

      -- Restart Liquidsoap button
      Button.render
        ( Button.defaults
            & Button.tinted Button.Warning
            & Button.with
              [ hxPost_ [i|/#{restartLiquidsoapUrl}|],
                hxSwap_ "none",
                hxConfirm_ "Are you sure you want to restart Liquidsoap? This will interrupt audio playback for a few seconds.",
                hxDisabledElt_ "this"
              ]
        )
        "RESTART LIQUIDSOAP"

      -- Stop/Start Stream toggle button (based on whether Icecast is reachable)
      if icecastReachable
        then
          Button.render
            ( Button.defaults
                & Button.tinted Button.Error
                & Button.with
                  [ hxPost_ [i|/#{stopStreamUrl}|],
                    hxSwap_ "none",
                    hxConfirm_ "Are you sure you want to STOP the stream? This will shut down both Liquidsoap and Icecast, disconnecting all listeners.",
                    hxDisabledElt_ "this"
                  ]
            )
            "STOP STREAM"
        else
          Button.render
            ( Button.defaults
                & Button.tinted Button.Success
                & Button.with
                  [ hxPost_ [i|/#{startStreamUrl}|],
                    hxSwap_ "none",
                    hxConfirm_ "Start the stream? This will start Icecast and Liquidsoap.",
                    hxDisabledElt_ "this"
                  ]
            )
            "START STREAM"

--------------------------------------------------------------------------------

-- | Stream status display section.
--
-- Three states: Icecast unreachable (red), reachable but no source (green),
-- reachable with active source (green + full stats).
statusSection :: Bool -> Maybe IcecastStatus -> Lucid.Html ()
statusSection False _ =
  panel $ do
    statusHeader False
    Lucid.div_ [class_ $ base [Tokens.fgMuted, Tokens.textSm]] $
      Lucid.p_ "Unable to connect to stream. Check that Icecast is running and the metadata URL is correct."
statusSection True Nothing =
  panel $ do
    statusHeader True
    Lucid.div_ [class_ $ base [Tokens.fgMuted, Tokens.textSm]] $
      Lucid.p_ "Icecast is running but no active source is connected. Check that Liquidsoap is running."
statusSection True (Just status) =
  panel $ do
    statusHeader True

    -- Now Playing
    Lucid.div_ [class_ $ base [Tokens.mb4]] $ do
      Lucid.div_ [class_ $ base [Tokens.textXs, Tokens.fgMuted, Tokens.mb2, "uppercase", "tracking-wide"]] "Now Playing"
      Lucid.div_ [class_ $ base [Tokens.fontBold]] $
        Lucid.toHtml $
          fromMaybe "Unknown" status.isTitle

    -- Stats grid
    Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.mb4] >> tablet ["grid-cols-4"]] $ do
      statBox "Listeners" $ maybe "0" (Lucid.toHtml . show) status.isListeners
      statBox "Peak" $ maybe "0" (Lucid.toHtml . show) status.isListenerPeak
      statBox "Bitrate" $ maybe "—" Lucid.toHtml status.isBitrate
      statBox "Genre" $ maybe "—" Lucid.toHtml status.isGenre

    -- Stream info
    Lucid.div_ [class_ $ base ["grid", "grid-cols-1", Tokens.gap4, Tokens.textSm] >> tablet ["grid-cols-2"]] $ do
      infoRow "Server" $ fromMaybe "—" status.isServerName
      infoRow "Description" $ fromMaybe "—" status.isServerDescription
      infoRow "Stream Started" $ maybe "—" formatTimestamp status.isStreamStart
      infoRow "Server Started" $ maybe "—" formatTimestamp status.isServerStart

-- | Status section header with green/red indicator dot.
statusHeader :: Bool -> Lucid.Html ()
statusHeader online =
  Lucid.div_ [class_ $ base ["flex", "items-center", "gap-2", Tokens.mb4]] $ do
    statusDot online
    Lucid.h3_ [class_ $ base [Tokens.fontBold, Tokens.textLg]] "STREAM STATUS"

-- | Green/red status indicator dot.
statusDot :: Bool -> Lucid.Html ()
statusDot online =
  Lucid.span_
    [ class_ $ base ["inline-block", "w-3", "h-3", "rounded-full", color]
    ]
    mempty
  where
    color = if online then "bg-[var(--theme-success)]" else "bg-[var(--theme-error)]"

-- | Stat box component
statBox :: Text -> Lucid.Html () -> Lucid.Html ()
statBox labelText valueHtml =
  Lucid.div_ [class_ $ base [Tokens.p3, Tokens.bgInverse, Tokens.fgInverse, "rounded"]] $ do
    Lucid.div_ [class_ $ base [Tokens.textXs, "opacity-70", Tokens.mb2]] $ Lucid.toHtml labelText
    Lucid.div_ [class_ $ base [Tokens.fontBold, Tokens.textLg]] valueHtml

-- | Info row component
infoRow :: Text -> Text -> Lucid.Html ()
infoRow labelText valueText =
  Lucid.div_ [] $ do
    Lucid.span_ [class_ $ base [Tokens.fgMuted]] $ Lucid.toHtml (labelText <> ": ")
    Lucid.span_ [] $ Lucid.toHtml valueText

-- | Format timestamp for display (just show as-is for now)
formatTimestamp :: Text -> Text
formatTimestamp = id

--------------------------------------------------------------------------------

-- | Playback history section
playbackHistorySection :: [PlaybackHistory.Model] -> Lucid.Html ()
playbackHistorySection [] =
  panel $ do
    Lucid.h3_ [class_ $ base [Tokens.fontBold, Tokens.textLg, Tokens.mb4]] "PLAYBACK HISTORY"
    Lucid.div_ [class_ $ base [Tokens.fgMuted, Tokens.textSm]] $
      Lucid.p_ "No playback history recorded yet."
playbackHistorySection history =
  panel $ do
    Lucid.h3_ [class_ $ base [Tokens.fontBold, Tokens.textLg, Tokens.mb4]] "PLAYBACK HISTORY"
    -- The table scrolls inside its box. Its header stays at the top of the
    -- box.
    renderTableWithBodyId
      "playback-history-body"
      TableConfig
        { headers =
            [ ColumnHeader "Started" AlignLeft,
              ColumnHeader "Track" AlignLeft,
              ColumnHeader "Artist" AlignLeft,
              ColumnHeader "Type" AlignLeft
            ],
          wrapperClass = "overflow-x-auto overflow-y-auto max-h-[640px]",
          tableClass = "w-full"
        }
      $ for_ history
      $ \entry ->
        -- A row is not a link, so it has no hover color.
        Lucid.tr_ [class_ $ base ["border-b", Tokens.borderMuted]] $ do
          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "whitespace-nowrap"]] $
            Lucid.toHtml $
              formatUTCTime entry.phStartedAt
          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]] $ do
            Lucid.div_ $ Lucid.toHtml entry.phTitle
            Lucid.div_ [class_ $ base [Tokens.textXs, Tokens.fgMuted, "truncate", "max-w-[400px]"]] $
              Lucid.toHtml $
                stripSourceUrlPrefix entry.phSourceUrl
          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]] $
            Lucid.toHtml (fromMaybe "" entry.phArtist)
          Lucid.td_ [class_ $ base [Tokens.p4]] $
            sourceTypeBadge entry.phSourceType

-- | A panel of the page: a detail card with a bottom margin.
panel :: Lucid.Html () -> Lucid.Html ()
panel = Card.section Card.Detail [Tokens.mb6]

-- | Format UTCTime for display in Pacific time
formatUTCTime :: UTCTime -> Text
formatUTCTime utc = Text.pack $ formatTime defaultTimeLocale "%Y-%m-%d %H:%M" (utcToPacific utc)

-- | Strip the S3 domain prefix from a source URL, keeping just the object key path.
--
-- >>> stripSourceUrlPrefix "https://production-kpbj-storage.sfo3.digitaloceanspaces.com/audio/episodes/2026/test.mp3"
-- "audio/episodes/2026/test.mp3"
--
-- >>> stripSourceUrlPrefix "/tmp/liq-process093338.mp3"
-- "/tmp/liq-process093338.mp3"
stripSourceUrlPrefix :: Text -> Text
stripSourceUrlPrefix url =
  case Text.stripPrefix "https://" url of
    Just rest -> case Text.breakOn "/" rest of
      (_, path) -> Text.drop 1 path -- drop the leading "/"
    Nothing -> url
