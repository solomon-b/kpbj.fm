{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Episodes.New.Get.Templates.Form
  ( episodeUploadForm,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEpisodesLinks, dashboardShowsLinks, rootLink)
import API.Types
import Component.Form.Hints (markdownHint)
import Component.Form.ScheduleSlot (SlotChoice (..), scheduleSlotField)
import Component.TrackListingEditor qualified as TrackListingEditor
import Data.String.Interpolate (i)
import Data.Text (Text)
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.Form.Builder
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

episodesNewPostUrl :: Slug -> Links.URI
episodesNewPostUrl showSlug = Links.linkURI $ dashboardShowsLinks.episodeNewPost showSlug

--------------------------------------------------------------------------------

-- | Episode upload form using V2 FormBuilder
episodeUploadForm ::
  -- | Upload URL (bypasses Cloudflare in production)
  Text ->
  Shows.Model ->
  [ShowSchedule.UpcomingShowDate] ->
  UserMetadata.Model ->
  Lucid.Html ()
episodeUploadForm uploadUrl showModel upcomingDates _userMeta = do
  renderForm config form
  where
    postUrl = [i|/#{episodesNewPostUrl (Shows.slug showModel)}|]
    -- Cancel goes back to the episodes list of the show, as on the edit page.
    cancelUrl = rootLink $ dashboardEpisodesLinks.list (Shows.slug showModel) Nothing

    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = postUrl,
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcSectionLook = CardSections,
          fcHtmxSwap = Just "innerHTML"
        }

    form :: FormBuilder
    form = do
      -- Hidden fields
      hidden "show_id" [i|#{Shows.id showModel}|]

      -- Episode Details Section
      section "EPISODE DETAILS" $ do
        -- Scheduled date field. A new episode has no slot, so no tile is
        -- selected at the start.
        scheduleSlotField SelectSlot upcomingDates

        textareaField "description" 6 $ do
          label "Episode Description"
          placeholder "Describe what listeners can expect from this episode..."
          hint (markdownHint <> " Up to 5000 characters.")
          required
          maxLength 5000

        textField "tags" $ do
          label "Tags"
          placeholder "industrial, ambient, glitch, experimental (comma separated)"
          hint "Optional. Comma-separated list of genres/themes"
          maxLength 500

      -- Media Files Section
      section "MEDIA FILES" $ do
        stagedAudioField "audio_file" uploadUrl "episode_audio" $ do
          label "Episode Audio"
          hint "Upload an MP3. Maximum 500MB. The episode must end two to three minutes before the slot ends, so the station break fits. A 1 hour slot takes 57:00 to 58:00 of audio."
          maxSize 500

        imageField "artwork_file" $ do
          label "Episode Artwork"
          maxSize 5
          aspectRatio (1, 1)

      -- Track listing section
      section "TRACK LISTING" $
        plain $
          TrackListingEditor.render
            TrackListingEditor.Config
              { TrackListingEditor.editorId = "new-episode-tracks",
                TrackListingEditor.initialTracks = [],
                TrackListingEditor.jsonFieldName = "tracks_json"
              }

      cancelButton cancelUrl "CANCEL"
      submitButton "SUBMIT"
