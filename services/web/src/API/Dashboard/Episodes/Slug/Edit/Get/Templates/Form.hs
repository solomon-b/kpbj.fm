{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Episodes.Slug.Edit.Get.Templates.Form
  ( template,
    EpisodeEditContext (..),
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEpisodesLinks, rootLink)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import Component.Form.Hints (markdownHint)
import Component.TopBar qualified as TopBar
import Component.TrackListingEditor qualified as TrackListingEditor
import Data.Maybe (fromMaybe)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (UTCTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Slug (Slug)
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Effects.Database.Tables.EpisodeTags qualified as EpisodeTags
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes (Model, artworkUrl, audioFilePath, description, episodeNumber, isUnaired)
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Lucid.Form.Builder
import Rel8 (Result)

--------------------------------------------------------------------------------

-- | Context required to render the episode edit form.
--
-- Groups all the data needed by the template into a single record,
-- making the function signature cleaner and easier to maintain.
data EpisodeEditContext = EpisodeEditContext
  { -- | URL for audio uploads (environment-specific, bypasses Cloudflare in prod)
    eecUploadUrl :: Text,
    -- | Storage backend for building media URLs
    eecBackend :: StorageBackend,
    -- | Current time for determining if uploads are allowed
    eecCurrentTime :: UTCTime,
    -- | The show this episode belongs to
    eecShow :: Shows.Model,
    -- | The episode being edited
    eecEpisode :: Episodes.Model,
    -- | Track listing for the episode
    eecTracks :: [EpisodeTrack.Model],
    -- | Tags associated with the episode
    eecTags :: [EpisodeTags.Model],
    -- | The episode's own schedule template, which carries its air time
    eecTemplate :: Maybe (ShowSchedule.ScheduleTemplate Result),
    -- | Current schedule slot (if template exists)
    eecCurrentSlot :: Maybe ShowSchedule.UpcomingShowDate,
    -- | Available future schedule slots
    eecUpcomingDates :: [ShowSchedule.UpcomingShowDate],
    -- | Whether the user has staff-level permissions or higher
    eecIsStaff :: Bool
  }

--------------------------------------------------------------------------------

episodeIndexUrl :: Slug -> Text
episodeIndexUrl showSlug = rootLink $ dashboardEpisodesLinks.list showSlug Nothing

--------------------------------------------------------------------------------

-- | Episode edit template.
--
-- Renders the edit form for an existing episode, including:
--
-- - Episode details (description, tags)
-- - Schedule slot selection (if in future or user is staff)
-- - Media file uploads (audio, artwork) if uploads are allowed
-- - Track listing editor
-- - Publish status toggle
template :: EpisodeEditContext -> Dashboard.Page
template ctx =
  Dashboard.page
    (Dashboard.TopBar (TopBar.summary [Lucid.toHtml $ "Episode #" <> episodeNumText]) mempty)
    (renderForm config form)
  where
    -- Extract from context
    showModel = ctx.eecShow
    episode = ctx.eecEpisode
    tracks = ctx.eecTracks
    episodeTags = ctx.eecTags
    mCurrentSlot = ctx.eecCurrentSlot
    upcomingDates = ctx.eecUpcomingDates
    isStaff = ctx.eecIsStaff
    uploadUrl = ctx.eecUploadUrl
    backend = ctx.eecBackend
    currentTime = ctx.eecCurrentTime

    -- Derived values
    showSlugText = display showModel.slug
    episodeNum = episode.episodeNumber
    episodeNumText = display episodeNum
    episodeBackUrl = episodeIndexUrl showModel.slug
    descriptionValue = fromMaybe "" episode.description
    -- Audio and schedule changes are allowed if the episode has not aired OR
    -- the user is staff/admin. Artwork is always editable.
    allowAudioChange = Episodes.isUnaired currentTime ctx.eecTemplate episode || isStaff
    allowScheduleChange = allowAudioChange
    audioUrl = maybe "" (buildMediaUrl backend) episode.audioFilePath
    artworkUrl = maybe "" (buildMediaUrl backend) episode.artworkUrl

    -- Encode the schedule slot as "template_id|air_date" for the form.
    -- The form does not send the air time. The handler reads the air time from
    -- the template, so the form cannot ask for a time the slot does not hold.
    encodeScheduleValue :: ShowSchedule.UpcomingShowDate -> Text.Text
    encodeScheduleValue usd =
      display (ShowSchedule.usdTemplateId usd) <> "|" <> Text.pack (show $ ShowSchedule.usdShowDate usd)

    postUrl = [i|/dashboard/episodes/#{showSlugText}/#{episodeNumText}/edit|]

    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = postUrl,
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcHtmxSwap = Just "innerHTML"
        }

    -- Format current tags as comma-separated string
    currentTagsValue :: Text.Text
    currentTagsValue = Text.intercalate ", " $ map EpisodeTags.etName episodeTags

    form :: FormBuilder
    form = do
      section "EPISODE DETAILS" $ do
        -- Schedule slot section (only shown if episode is in future or user is staff)
        when allowScheduleChange $ do
          section "SCHEDULE SLOT" $ do
            case (mCurrentSlot, upcomingDates) of
              (Nothing, []) ->
                -- Unscheduled with no available slots — read-only display
                plain $
                  Lucid.div_ $ do
                    Lucid.label_ [class_ $ base ["block", Tokens.fontBold, Tokens.mb2]] "Scheduled Date"
                    Lucid.div_
                      [class_ $ base [Tokens.fullWidth, Tokens.p3, Tokens.border2, Tokens.borderDefault, Tokens.bgAlt, "font-mono", Tokens.textSm]]
                      "Unscheduled"
                    Lucid.p_
                      [class_ $ base [Tokens.textSm, Tokens.fgMuted, "mt-2", "italic"]]
                      "No available time slots."
              (Nothing, _) ->
                -- Unscheduled with available slots — allow assigning
                selectField "scheduled_date" $ do
                  label "Scheduled Date"
                  hint "Choose when this episode will air"
                  addOptionSelected "" "Unscheduled (Current)"
                  mapM_ (\usd -> addOption (encodeScheduleValue usd) (display usd)) upcomingDates
              (Just currentSlot, _) ->
                -- Scheduled — allow rescheduling, or clearing the slot
                selectField "scheduled_date" $ do
                  label "Scheduled Date"
                  hint "Choose when this episode will air"
                  addOptionSelected (encodeScheduleValue currentSlot) (display currentSlot <> " (Current)")
                  mapM_ (\usd -> addOption (encodeScheduleValue usd) (display usd)) upcomingDates
                  addOption "" "Unscheduled"

        textareaField "description" 6 $ do
          label "Description"
          placeholder "Describe this episode. What tracks did you play? Any special guests or themes?"
          hint (markdownHint <> " Up to 5000 characters.")
          value descriptionValue
          maxLength 5000

        textField "tags" $ do
          label "Tags"
          placeholder "industrial, ambient, glitch, experimental (comma separated)"
          hint "Optional. Comma-separated list of genres/themes"
          value currentTagsValue
          maxLength 500

      section "MEDIA FILES" $ do
        when allowAudioChange $
          stagedAudioField "episode_audio" uploadUrl "episode_audio" $ do
            label "Episode Audio"
            hint "Upload an MP3. Maximum 500MB. The episode must end two to three minutes before the slot ends, so the station break fits. A 1 hour slot takes 57:00 to 58:00 of audio."
            maxSize 500
            currentFile audioUrl

        imageField "episode_artwork" $ do
          label "Episode Artwork"
          maxSize 5
          aspectRatio (1, 1)
          currentFile artworkUrl

      section "TRACK LISTING" $ do
        plain $
          TrackListingEditor.render
            TrackListingEditor.Config
              { TrackListingEditor.editorId = "edit-episode-tracks",
                TrackListingEditor.initialTracks = map TrackListingEditor.fromEpisodeTrack tracks,
                TrackListingEditor.jsonFieldName = "tracks_json"
              }

      cancelButton episodeBackUrl "CANCEL"
      submitButton "SAVE CHANGES"
