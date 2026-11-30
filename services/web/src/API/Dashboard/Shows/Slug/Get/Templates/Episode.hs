{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Get.Templates.Episode
  ( renderLatestEpisode,
    renderEpisodeCard,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEpisodesLinks, rootLink)
import API.Types
import Component.AudioPlayer.Waveform qualified as WaveformPlayer
import Component.Card qualified as Card
import Component.InlineAudioPlayer (renderInlineAudioPlayer)
import Control.Monad (forM_, unless)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Domain.Types.Timezone (formatDateLong)
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Markdown (markdownToPlainText, renderContent)
import Lucid qualified
import Lucid.HTMX

--------------------------------------------------------------------------------

-- | The latest episode of the show: a detail card with the description, the
-- audio player, and the first tracks.
renderLatestEpisode :: StorageBackend -> Shows.Model -> Episodes.Model -> [EpisodeTrack.Model] -> Lucid.Html ()
renderLatestEpisode backend showModel episode tracks =
  Card.card Card.Detail [Tokens.mb6] $ do
    renderSectionTitle "Latest Episode"

    -- Episode header with image and info
    Lucid.div_ [class_ $ base ["flex", Tokens.gap4, Tokens.mb4]] $ do
      renderArtwork backend episode
      Lucid.div_ [class_ $ base ["flex-grow"]] $ do
        renderEpisodeTitle showModel episode
        renderAirLine episode
        forM_ episode.description $ \description ->
          Lucid.div_ [class_ $ base [Tokens.textSm]] $ renderContent description

    -- Audio player (if audio file path exists)
    forM_ episode.audioFilePath $ \audioPath -> do
      let showTitle = showModel.title
          episodeNum = episode.episodeNumber
          episodeId = episode.id
          playerId :: Text
          playerId = [i|dashboard-show-episode-#{episodeId}|]
          playerTitle :: Text
          playerTitle = [i|#{showTitle} - Episode #{episodeNum}|]
      Lucid.div_ [class_ $ base [Tokens.mb4]] $
        WaveformPlayer.render
          WaveformPlayer.Config
            { WaveformPlayer.playerId = playerId,
              WaveformPlayer.audioUrl = buildMediaUrl backend audioPath,
              WaveformPlayer.title = playerTitle,
              WaveformPlayer.fileInputId = Nothing,
              WaveformPlayer.containerClasses = Nothing,
              WaveformPlayer.buttonClasses = Nothing,
              WaveformPlayer.progressBarClasses = Nothing,
              WaveformPlayer.progressFillClasses = Nothing,
              WaveformPlayer.timeDisplayClasses = Nothing
            }

    -- Track Listing
    unless (null tracks) $ do
      Lucid.h4_ [class_ $ base [Tokens.fontBold, Tokens.textSm, Tokens.mb2]] "Track Listing"
      Lucid.div_ [class_ $ base [Tokens.textSm]] $
        mapM_ renderTrack tracks
  where
    -- A track is not a link, so it has no hover color.
    renderTrack :: EpisodeTrack.Model -> Lucid.Html ()
    renderTrack track =
      Lucid.div_ [class_ $ base ["py-2", "border-b", Tokens.borderMuted]] $ do
        Lucid.span_ [class_ $ base [Tokens.fontMedium]] $ "\"" <> Lucid.toHtml track.title <> "\""
        " - "
        Lucid.span_ $ Lucid.toHtml track.artist

-- | One episode in the list of the earlier episodes: an inset card with a
-- short description and a small audio player.
renderEpisodeCard :: StorageBackend -> Shows.Model -> Episodes.Model -> Lucid.Html ()
renderEpisodeCard backend showModel episode =
  Card.card Card.Inset [Tokens.mb4] $
    Lucid.div_ [class_ $ base ["flex", Tokens.gap4]] $ do
      renderArtwork backend episode
      Lucid.div_ [class_ $ base ["flex-grow"]] $ do
        Lucid.div_ [class_ $ base ["flex", "items-center", "justify-between", Tokens.gap4]] $ do
          renderEpisodeTitle showModel episode
          forM_ episode.audioFilePath $ \audioPath ->
            renderInlineAudioPlayer (buildMediaUrl backend audioPath)
        renderAirLine episode

        -- Episode description
        forM_ episode.description $ \description -> do
          -- Strip Markdown first, so the cut does not split a link or a marker.
          let plainDesc = markdownToPlainText description
              truncatedDesc = Text.take 200 plainDesc
          Lucid.p_ [class_ $ base [Tokens.textSm]] $
            Lucid.toHtml $
              truncatedDesc <> if Text.length plainDesc > 200 then "..." else ""

--------------------------------------------------------------------------------

-- | The title of a section, as on the other detail pages.
renderSectionTitle :: Lucid.Html () -> Lucid.Html ()
renderSectionTitle = Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]]

-- | The artwork of an episode, or a note when it has none.
renderArtwork :: StorageBackend -> Episodes.Model -> Lucid.Html ()
renderArtwork backend episode =
  Lucid.div_ [class_ $ base ["w-24", "h-24", Tokens.bgAlt, Tokens.border2, Tokens.borderMuted, "flex", "items-center", "justify-center", Tokens.textXs, Tokens.fgMuted, "flex-shrink-0"]] $
    case episode.artworkUrl of
      Just artworkPath ->
        Lucid.img_ [Lucid.src_ (buildMediaUrl backend artworkPath), Lucid.alt_ "Episode artwork", class_ $ base [Tokens.fullWidth, "h-full", "object-cover"]]
      Nothing -> "No artwork"

-- | The title of an episode. It links to the episode page of the dashboard.
renderEpisodeTitle :: Shows.Model -> Episodes.Model -> Lucid.Html ()
renderEpisodeTitle showModel episode =
  Lucid.h4_ [class_ $ base [Tokens.fontBold, Tokens.mb2]] $
    Lucid.a_
      [ Lucid.href_ detailUrl,
        hxGet_ detailUrl,
        hxTarget_ "#main-content",
        hxPushUrl_ "true",
        class_ $ base ["hover:underline"]
      ]
      ("Episode " <> Lucid.toHtml (show episode.episodeNumber))
  where
    detailUrl :: Text
    detailUrl = rootLink $ dashboardEpisodesLinks.detail showModel.slug episode.episodeNumber

-- | The air date and the length of an episode.
renderAirLine :: Episodes.Model -> Lucid.Html ()
renderAirLine episode =
  Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb2]] $ do
    case episode.airDate of
      Just airDate -> "Aired: " <> Lucid.toHtml (formatDateLong airDate)
      Nothing -> "Unscheduled"
    forM_ episode.durationSeconds $ \duration ->
      let hours = duration `div` 3600
          minutes = (duration `mod` 3600) `div` 60
       in if hours > 0
            then " • Duration: " <> Lucid.toHtml (show hours) <> "h " <> Lucid.toHtml (show minutes) <> "min"
            else " • Duration: " <> Lucid.toHtml (show minutes) <> "min"
