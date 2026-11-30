module API.Dashboard.Events.Slug.Get.Templates.Page where

--------------------------------------------------------------------------------

import API.Links (dashboardEventsLinks, rootLink)
import API.Types (DashboardEventsRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Component.TopBar qualified as TopBar
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.Events qualified as Events
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Markdown (renderContent)
import Lucid qualified

-- | The button that opens the new event form.
newEventButton :: Lucid.Html ()
newEventButton =
  TopBar.action (rootLink dashboardEventsLinks.newGet) "New Event"

-- | Event detail template
template ::
  Events.Model ->
  Maybe UserMetadata.Model ->
  Dashboard.Page
template event mAuthor = Dashboard.narrow . Dashboard.page (Dashboard.TopBar mempty newEventButton) $ do
  Lucid.div_ [Lucid.class_ Tokens.fullWidth] $ do
    -- Header with title
    Card.card Card.Detail [Tokens.mb6] $ do
      Lucid.div_ [Lucid.class_ Tokens.mb4] $ do
        Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] $
          Lucid.toHtml event.emTitle
        renderStatusBadge event.emStatus

      -- Metadata
      Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.textSm, Tokens.fgMuted, "mt-4", "pt-4", "border-t", Tokens.borderMuted]] $ do
        Lucid.div_ [] $ do
          Lucid.span_ [Lucid.class_ Tokens.fontBold] "Organizer: "
          case mAuthor of
            Just author -> Lucid.toHtml author.mDisplayName
            Nothing -> Lucid.span_ [Lucid.class_ Tokens.fgMuted] "Unknown"
        Lucid.div_ [] $ do
          Lucid.span_ [Lucid.class_ Tokens.fontBold] "Created: "
          Lucid.toHtml $ formatDateTime event.emCreatedAt
        Lucid.div_ [] $ do
          Lucid.span_ [Lucid.class_ Tokens.fontBold] "Updated: "
          Lucid.toHtml $ formatDateTime event.emUpdatedAt

    -- Date & Time
    Card.card Card.Detail [Tokens.mb6] $ do
      Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Date & Time"
      Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.textSm]] $ do
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted]] "Start: "
          Lucid.toHtml $ formatDateTimeFull event.emStartsAt
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted]] "End: "
          Lucid.toHtml $ formatDateTimeFull event.emEndsAt

    -- Location
    Card.card Card.Detail [Tokens.mb6] $ do
      Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Location"
      Lucid.div_ [Lucid.class_ Tokens.textSm] $ do
        Lucid.p_ [Lucid.class_ Tokens.fontBold] $
          Lucid.toHtml event.emLocationName
        Lucid.p_ [class_ $ base [Tokens.fgMuted, "mt-1"]] $
          Lucid.toHtml event.emLocationAddress

    -- Description
    Card.card Card.Detail [] $ do
      Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Description"
      renderContent event.emDescription

renderStatusBadge :: Events.Status -> Lucid.Html ()
renderStatusBadge = \case
  Events.Published -> Badge.badge Badge.Regular Badge.Success "Published"
  Events.Draft -> Badge.badge Badge.Regular Badge.Warning "Draft"

formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y"

formatDateTimeFull :: UTCTime -> String
formatDateTimeFull = formatTime defaultTimeLocale "%b %d, %Y at %l:%M %p" . utcToPacific
