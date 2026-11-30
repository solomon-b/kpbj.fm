{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Events.Slug.Edit.Get.Templates.Form
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEventsLinks)
import API.Types (DashboardEventsRoutes (..))
import Component.Card qualified as Card
import Component.Form.Hints (markdownHint)
import Component.Gallery.EventGalleryEditor (GalleryImageView (..), renderEventGalleryEditor)
import Data.Maybe (fromMaybe)
import Data.String.Interpolate (i)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Slug (Slug)
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Domain.Types.Timezone (formatPacificForDateTimeInput)
import Effects.Database.Tables.EventImages qualified as EventImages
import Effects.Database.Tables.Events qualified as Events
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.Form.Builder
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- URL helpers
dashboardEventsGetUrl :: Links.URI
dashboardEventsGetUrl = Links.linkURI $ dashboardEventsLinks.list Nothing

eventDetailUrl :: Events.Id -> Slug -> Links.URI
eventDetailUrl eventId slug = Links.linkURI $ dashboardEventsLinks.detail eventId slug

eventEditPostUrl :: Events.Id -> Slug -> Links.URI
eventEditPostUrl eventId slug = Links.linkURI $ dashboardEventsLinks.editPost eventId slug

--------------------------------------------------------------------------------

-- | Event edit template using V2 FormBuilder
template :: StorageBackend -> Events.Model -> [EventImages.Model] -> UserMetadata.Model -> Lucid.Html ()
template backend event galleryImages userMeta = do
  renderFormHeader event userMeta eventBackUrl
  renderForm config form
  where
    eventId = event.emId
    eventSlug = event.emSlug
    eventBackUrl = eventDetailUrl eventId eventSlug
    eventEditUrl = eventEditPostUrl eventId eventSlug
    imageUrl = maybe "" (buildMediaUrl backend) event.emPosterImageUrl
    galleryViews =
      [ GalleryImageView
          { givId = EventImages.unId (EventImages.eviId img),
            givUrl = buildMediaUrl backend (EventImages.eviImagePath img),
            givCaption = EventImages.eviCaption img,
            givAltText = EventImages.eviAltText img
          }
      | img <- galleryImages
      ]
    startsAtValue = formatPacificForDateTimeInput event.emStartsAt
    endsAtValue = formatPacificForDateTimeInput event.emEndsAt

    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = [i|/#{eventEditUrl}|],
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcSectionLook = CardSections,
          fcHtmxSwap = Just "innerHTML"
        }

    form :: FormBuilder
    form = do
      -- Event Details Section
      section "EVENT DETAILS" $ do
        textField "title" $ do
          label "Event Title"
          placeholder "e.g. KPBJ Spring Concert"
          value event.emTitle
          required
          minLength 3
          maxLength 200

        textareaField "description" 8 $ do
          label "Event Description"
          placeholder "Describe your event. Include any special details, what attendees should expect, what to bring, etc."
          value event.emDescription
          hint markdownHint
          required
          minLength 10
          maxLength 5000

        urlField "ticket_url" $ do
          label "Ticket / RSVP Link"
          placeholder "https://eventbrite.com/e/..."
          value (fromMaybe "" event.emTicketUrl)
          hint "Optional. Link to an external ticket or RSVP page."
          maxLength 2000

        imageField "poster_image" $ do
          label "Event Poster Image"
          maxSize 10
          aspectRatio (3, 4)
          currentFile imageUrl

        toggleField "featured_on_homepage" $ do
          offLabel "No"
          onLabel "Yes"
          offValue "false"
          onValue "true"
          when event.emFeaturedOnHomepage checked
          hint "Display this event's flyer on the homepage"

      -- Date & Time Section
      section "DATE & TIME" $ do
        dateTimeField "starts_at" $ do
          label "Start Date & Time"
          value startsAtValue
          required

        dateTimeField "ends_at" $ do
          label "End Date & Time"
          hint "Must be after start time"
          value endsAtValue
          required
          customValidation "new Date(this.fields.ends_at.value) > new Date(this.fields.starts_at.value)" "End time must be after start time"

      -- Location Section
      section "LOCATION" $ do
        textField "location_name" $ do
          label "Venue Name"
          placeholder "e.g. Shadow Hills Community Center"
          value event.emLocationName
          required
          minLength 3
          maxLength 200

        textField "location_address" $ do
          label "Address"
          placeholder "e.g. 1247 Underground Ave, Shadow Hills, CA"
          value event.emLocationAddress
          required
          minLength 3
          maxLength 500

      -- Optional post-event photo gallery (embedded Alpine.js component; its
      -- hidden inputs submit with this form's multipart POST). No cropping.
      plain $ renderEventGalleryEditor 10 galleryViews

      footerToggle "status" $ do
        offLabel "Draft"
        onLabel "Published"
        offValue "draft"
        onValue "published"
        when (event.emStatus == Events.Published) checked
        hint "Toggle to publish immediately"

      cancelButton [i|/#{eventBackUrl}|] "CANCEL"
      submitButton "UPDATE EVENT"

--------------------------------------------------------------------------------
-- Form Header (rendered OUTSIDE <form>)

renderFormHeader :: Events.Model -> UserMetadata.Model -> Links.URI -> Lucid.Html ()
renderFormHeader event userMeta eventBackUrl = do
  Card.section Card.Header [] $ do
    Lucid.div_ [class_ $ base ["flex", "items-center", "justify-between"]] $ do
      Lucid.div_ $ do
        Lucid.h1_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] "EDIT EVENT"
        Lucid.div_ [class_ $ base [Tokens.fgMuted, Tokens.textSm]] $ do
          Lucid.strong_ "Event: "
          Lucid.toHtml event.emTitle
          " • "
          Lucid.strong_ "Editor: "
          Lucid.toHtml userMeta.mDisplayName
      Lucid.div_ [class_ $ base ["space-x-4"]] $ do
        Lucid.a_
          [ Lucid.href_ [i|/#{eventBackUrl}|],
            hxGet_ [i|/#{eventBackUrl}|],
            hxTarget_ "#main-content",
            hxPushUrl_ "true",
            class_ $ base [Tokens.infoText, Tokens.hoverBg, Tokens.textSm, "underline"]
          ]
          "<- BACK TO EVENT"
        Lucid.a_
          [ Lucid.href_ [i|/#{dashboardEventsGetUrl}|],
            hxGet_ [i|/#{dashboardEventsGetUrl}|],
            hxTarget_ "#main-content",
            hxPushUrl_ "true",
            class_ $ base [Tokens.infoText, Tokens.hoverBg, Tokens.textSm, "underline"]
          ]
          "VIEW EVENTS"
