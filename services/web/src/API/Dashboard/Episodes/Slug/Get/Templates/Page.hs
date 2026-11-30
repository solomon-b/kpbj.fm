{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Episodes.Slug.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import Component.AudioPlayer.Waveform qualified as WaveformPlayer
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Domain.Types.Timezone (formatDateLong)
import Effects.Database.Tables.EpisodeTags qualified as EpisodeTags
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Markdown (renderContent)
import Lucid qualified

--------------------------------------------------------------------------------

-- | Dashboard episode detail template
template :: StorageBackend -> UserMetadata.Model -> Shows.Model -> Episodes.Model -> [EpisodeTrack.Model] -> [EpisodeTags.Model] -> Lucid.Html ()
template backend _userMeta showModel episode tracks tags = do
  -- Episode details with artwork
  Card.card Card.Detail [Tokens.mb6] $
    Lucid.div_ [class_ $ base ["flex", Tokens.gap6]] $ do
      -- Episode artwork
      Lucid.div_ [class_ $ base ["w-48", "h-48", Tokens.bgAlt, Tokens.border2, Tokens.borderMuted, "flex", "items-center", "justify-center", "text-xs", Tokens.fgMuted, "flex-shrink-0"]] $ do
        case episode.artworkUrl of
          Just artworkPath ->
            Lucid.img_
              [ Lucid.src_ (buildMediaUrl backend artworkPath),
                Lucid.alt_ "Episode artwork",
                class_ $ base [Tokens.fullWidth, "h-full", "object-cover"]
              ]
          Nothing -> "No artwork"

      -- Episode metadata
      Lucid.div_ [class_ $ base ["flex-grow"]] $ do
        Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb4]] $
          "Episode " <> Lucid.toHtml (show episode.episodeNumber)

        -- Episode info grid
        Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.textSm, Tokens.mb4]] $ do
          -- Status (only show if archived)
          when (isJust episode.deletedAt) $
            renderInfo "Status" (Badge.badge Badge.Compact Badge.Error "ARCHIVED")

          -- The date the episode airs on
          renderInfo "Scheduled" $ maybe "Unscheduled" (Lucid.toHtml . formatDateLong) episode.airDate

          -- Published date
          forM_ episode.publishedAt $ \publishedAt ->
            renderInfo "Published" (Lucid.toHtml (formatTime defaultTimeLocale "%B %d, %Y" publishedAt))

          -- Duration
          forM_ episode.durationSeconds $ \duration -> do
            let hours = duration `div` 3600
                minutes = (duration `mod` 3600) `div` 60
            renderInfo "Duration" $
              if hours > 0
                then Lucid.toHtml (show hours) <> "h " <> Lucid.toHtml (show minutes) <> "min"
                else Lucid.toHtml (show minutes) <> "min"

        -- Episode description
        maybe mempty renderContent episode.description

        -- Episode tags
        unless (null tags) $ do
          Lucid.div_ [class_ $ base ["flex", "flex-wrap", "items-center", Tokens.gap2, Tokens.mt4, Tokens.textSm]] $ do
            Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted]] "Tags:"
            mapM_ renderTag tags

  -- Audio player section
  forM_ episode.audioFilePath $ \audioPath -> do
    let episodeNum = episode.episodeNumber
        episodeIdVal = episode.id
        audioUrl :: Text
        audioUrl = buildMediaUrl backend audioPath
        playerId :: Text
        playerId = [i|dashboard-episode-#{episodeIdVal}|]
        showTitle = showModel.title
        episodeMetadata :: Text
        episodeMetadata = [i|#{showTitle} - Episode #{episodeNum}|]

    Card.card Card.Detail [Tokens.mb6] $ do
      renderSectionTitle "Preview Audio"
      WaveformPlayer.render
        WaveformPlayer.Config
          { WaveformPlayer.playerId = playerId,
            WaveformPlayer.audioUrl = audioUrl,
            WaveformPlayer.title = episodeMetadata,
            WaveformPlayer.fileInputId = Nothing,
            WaveformPlayer.containerClasses = Nothing,
            WaveformPlayer.buttonClasses = Nothing,
            WaveformPlayer.progressBarClasses = Nothing,
            WaveformPlayer.progressFillClasses = Nothing,
            WaveformPlayer.timeDisplayClasses = Nothing
          }

  -- Track listing section
  unless (null tracks) $
    Card.card Card.Detail [] $ do
      renderSectionTitle $ "Track Listing (" <> Lucid.toHtml (show (length tracks)) <> " tracks)"
      Lucid.div_ [] $
        mapM_ renderTrackRow tracks

--------------------------------------------------------------------------------

-- | The title of a section, as on the other detail pages.
renderSectionTitle :: Lucid.Html () -> Lucid.Html ()
renderSectionTitle = Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]]

-- | One item of the info grid: a muted label, then the value.
renderInfo :: Text -> Lucid.Html () -> Lucid.Html ()
renderInfo label value =
  Lucid.div_ $ do
    Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted]] (Lucid.toHtml (label <> ": "))
    value

renderTag :: EpisodeTags.Model -> Lucid.Html ()
renderTag tag =
  Badge.badge Badge.Compact Badge.Neutral (Lucid.toHtml ("#" <> EpisodeTags.etName tag))

--------------------------------------------------------------------------------

-- | A track of the episode. The row is not a link, so it has no hover color.
renderTrackRow :: EpisodeTrack.Model -> Lucid.Html ()
renderTrackRow track = do
  Lucid.div_ [class_ $ base ["flex", "justify-between", "items-start", "py-2", "border-b", Tokens.borderMuted]] $ do
    -- Track number
    Lucid.div_ [class_ $ base ["w-8", "flex-shrink-0", Tokens.fgMuted, "font-mono", Tokens.textSm]] $
      Lucid.toHtml (show track.trackNumber <> ".")

    -- Track info
    Lucid.div_ [class_ $ base ["flex-grow"]] $ do
      Lucid.div_ [class_ $ base ["font-medium", Tokens.fgPrimary]] $ do
        "\"" <> Lucid.toHtml track.title <> "\""

      Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] $ do
        Lucid.toHtml track.artist
