{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}

-- | Type-safe link generation for all API routes.
--
-- This module provides link records that can be imported and used with
-- record dot syntax. It only depends on API.Types (route type definitions),
-- not on handler modules.
--
-- Usage:
--
-- @
-- import API.Links (apiLinks, blogLinks)
-- import Servant.Links qualified as Links
--
-- blogPostUrl postId slug = Links.linkURI $ blogLinks.postWithSlug postId slug
-- aboutUrl = Links.linkURI apiLinks.aboutGet
-- @
module API.Links
  ( -- * Link helpers
    rootLink,

    -- * Link generation structures
    apiLinks,
    archiveLink,
    stationFeedLink,
    showFeedLink,
    blogLinks,
    eventsLinks,
    scheduleLink,
    showsLinks,
    showBlogLinks,
    showEpisodesLinks,
    userLinks,
    dashboardLinks,
    dashboardAdminLinks,
    dashboardAirBreaksLinks,
    dashboardTimelineLink,
    dashboardStationBlogLinks,
    dashboardStationIdsLinks,
    dashboardEphemeralUploadsLinks,
    dashboardShowsLinks,
    dashboardShowEpisodesLinks,
    dashboardShowBlogLinks,
    dashboardShowPromosLinks,
    dashboardEventsLinks,
    dashboardUsersLinks,
    dashboardSitePagesLinks,
    dashboardStreamStatusLinks,
    dashboardMissingEpisodesLink,
    dashboardEmailSendsLink,
    dashboardAnalyticsLinks,
    dashboardInvitationsLinks,
    dashboardNewsletterSubscribersLinks,
    dashboardNotificationsLinks,
    dashboardPsasLinks,
    dashboardAnnouncementsLinks,
    dashboardPromosLinks,
    dashboardUnderwritingLinks,
    dashboardUnderwritersLinks,
    dashboardStoreLinks,
    dashboardStoreProductsLinks,
    dashboardStoreSettingsLinks,
    dashboardStoreOrdersLinks,
    storeLinks,
    storeApiLinks,
    inviteLinks,
    staticAssetLink,
  )
where

--------------------------------------------------------------------------------

import API.Types
import Data.Text (Text)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.Slug (Slug)
import Domain.Types.WeekOffset (WeekOffset)
import Servant.Links (AsLink, Link, allFieldLinks)
import Web.HttpApiData qualified as Http

--------------------------------------------------------------------------------

-- | Convert a Servant Link to a root-relative URL path for HTML.
--
-- Servant's 'Link' produces relative paths (e.g., @"user/login"@).
-- For HTML href attributes, we need root-relative paths (e.g., @"/user/login"@)
-- to ensure links resolve correctly regardless of the current page's URL.
--
-- Usage:
--
-- @
-- Lucid.a_ [Lucid.href_ (rootLink $ userLinks.loginGet Nothing Nothing)] "Login"
-- @
rootLink :: Link -> Text
rootLink = ("/" <>) . Http.toUrlPiece

--------------------------------------------------------------------------------

-- | All API links generated from NamedRoutes structure
apiLinks :: Routes (AsLink Link)
apiLinks = allFieldLinks

-- | Blog route links
blogLinks :: BlogRoutes (AsLink Link)
blogLinks = apiLinks.blog

-- | Events route links
eventsLinks :: EventsRoutes (AsLink Link)
eventsLinks = apiLinks.events

-- | Schedule route link (top-level /schedule)
scheduleLink :: Maybe WeekOffset -> Link
scheduleLink = apiLinks.schedule

-- | Archive route link (episode archive page). Takes an optional page number.
archiveLink :: Maybe PageNumber -> Link
archiveLink = apiLinks.archiveGet

-- | Station RSS feed link (@/feed.xml@).
stationFeedLink :: Link
stationFeedLink = apiLinks.feedGet

-- | Shows route links
showsLinks :: ShowsRoutes (AsLink Link)
showsLinks = apiLinks.shows

-- | RSS feed link of one show (@/shows/:slug/feed.xml@).
showFeedLink :: Slug -> Link
showFeedLink = showsLinks.feed

-- | Show blog route links
showBlogLinks :: ShowBlogRoutes (AsLink Link)
showBlogLinks = showsLinks.blog

-- | Show episodes route links
showEpisodesLinks :: ShowEpisodesRoutes (AsLink Link)
showEpisodesLinks = showsLinks.episodes

-- | User auth route links
userLinks :: UserRoutes (AsLink Link)
userLinks = user apiLinks

-- | Dashboard route links
dashboardLinks :: DashboardRoutes (AsLink Link)
dashboardLinks = apiLinks.dashboard

-- | Dashboard admin route links
dashboardAdminLinks :: DashboardAdminRoutes (AsLink Link)
dashboardAdminLinks = dashboardLinks.admin

-- | Dashboard station blog route links
dashboardStationBlogLinks :: DashboardStationBlogRoutes (AsLink Link)
dashboardStationBlogLinks = stationBlog dashboardAdminLinks

-- | Dashboard station IDs route links
dashboardStationIdsLinks :: DashboardStationIdsRoutes (AsLink Link)
dashboardStationIdsLinks = dashboardAirBreaksLinks.stationIds

-- | Dashboard ephemeral uploads route links
dashboardEphemeralUploadsLinks :: DashboardEphemeralUploadsRoutes (AsLink Link)
dashboardEphemeralUploadsLinks = dashboardLinks.ephemeralUploads

-- | Dashboard shows route links
dashboardShowsLinks :: DashboardShowsRoutes (AsLink Link)
dashboardShowsLinks = dashboardLinks.shows

-- | Dashboard show episode route links
dashboardShowEpisodesLinks :: DashboardShowEpisodesRoutes (AsLink Link)
dashboardShowEpisodesLinks = dashboardShowsLinks.episodes

-- | Dashboard show blog route links
dashboardShowBlogLinks :: DashboardShowBlogRoutes (AsLink Link)
dashboardShowBlogLinks = dashboardShowsLinks.blog

-- | Dashboard show promo route links
dashboardShowPromosLinks :: DashboardShowPromosRoutes (AsLink Link)
dashboardShowPromosLinks = dashboardShowsLinks.promos

-- | Dashboard events route links
dashboardEventsLinks :: DashboardEventsRoutes (AsLink Link)
dashboardEventsLinks = dashboardAdminLinks.events

-- | Dashboard users route links
dashboardUsersLinks :: DashboardUsersRoutes (AsLink Link)
dashboardUsersLinks = dashboardAdminLinks.users

-- | Dashboard site pages route links
dashboardSitePagesLinks :: DashboardSitePagesRoutes (AsLink Link)
dashboardSitePagesLinks = dashboardAdminLinks.sitePages

-- | Dashboard stream status route links
dashboardStreamStatusLinks :: DashboardStreamStatusRoutes (AsLink Link)
dashboardStreamStatusLinks = dashboardAdminLinks.streamStatus

-- | Dashboard missing episodes link
dashboardMissingEpisodesLink :: Link
dashboardMissingEpisodesLink = dashboardAdminLinks.missingEpisodes

-- | Dashboard email sends link. The arguments are the label, the status, the search text, and the page.
dashboardEmailSendsLink :: Maybe Text -> Maybe Text -> Maybe Text -> Maybe PageNumber -> Link
dashboardEmailSendsLink = dashboardAdminLinks.emailSends

-- | Dashboard analytics route links.
dashboardAnalyticsLinks :: DashboardAnalyticsRoutes (AsLink Link)
dashboardAnalyticsLinks = dashboardAdminLinks.analytics

-- | Dashboard invitations route links.
dashboardInvitationsLinks :: DashboardInvitationsRoutes (AsLink Link)
dashboardInvitationsLinks = dashboardAdminLinks.invitations

-- | Dashboard newsletter subscribers route links.
dashboardNewsletterSubscribersLinks :: DashboardNewsletterSubscribersRoutes (AsLink Link)
dashboardNewsletterSubscribersLinks = dashboardAdminLinks.newsletterSubscribers

-- | Dashboard notification route links, under @/dashboard/notifications@.
dashboardNotificationsLinks :: DashboardNotificationsRoutes (AsLink Link)
dashboardNotificationsLinks = dashboardLinks.notifications

-- | Dashboard air break route links, under @/dashboard/air-breaks@.
dashboardAirBreaksLinks :: DashboardAirBreaksRoutes (AsLink Link)
dashboardAirBreaksLinks = dashboardLinks.airBreaks

-- | Dashboard day timeline link. Takes an optional @YYYY-MM-DD@ day.
dashboardTimelineLink :: Maybe Text -> Link
dashboardTimelineLink = dashboardAirBreaksLinks.timeline

-- | Dashboard PSA route links.
dashboardPsasLinks :: DashboardPsasRoutes (AsLink Link)
dashboardPsasLinks = dashboardAirBreaksLinks.psas

-- | Dashboard station announcement route links.
dashboardAnnouncementsLinks :: DashboardAnnouncementsRoutes (AsLink Link)
dashboardAnnouncementsLinks = dashboardAirBreaksLinks.announcements

-- | Dashboard show promo review route links, for staff.
dashboardPromosLinks :: DashboardPromosRoutes (AsLink Link)
dashboardPromosLinks = dashboardAirBreaksLinks.promos

-- | Dashboard underwriting announcement route links.
dashboardUnderwritingLinks :: DashboardUnderwritingRoutes (AsLink Link)
dashboardUnderwritingLinks = dashboardAirBreaksLinks.underwriting

-- | Dashboard underwriter route links.
dashboardUnderwritersLinks :: DashboardUnderwritersRoutes (AsLink Link)
dashboardUnderwritersLinks = dashboardAirBreaksLinks.underwriters

-- | Invite onboarding route links.
inviteLinks :: InviteRoutes (AsLink Link)
inviteLinks = apiLinks.invite

-- | Static asset link by filename.
staticAssetLink :: Text -> Link
staticAssetLink = apiLinks.staticGet

-- | Dashboard store route links.
dashboardStoreLinks :: DashboardStoreRoutes (AsLink Link)
dashboardStoreLinks = dashboardAdminLinks.store

-- | Dashboard store products route links.
dashboardStoreProductsLinks :: DashboardStoreProductsRoutes (AsLink Link)
dashboardStoreProductsLinks = dashboardStoreLinks.products

-- | Dashboard store settings route links.
dashboardStoreSettingsLinks :: DashboardStoreSettingsRoutes (AsLink Link)
dashboardStoreSettingsLinks = dashboardStoreLinks.settings

-- | Dashboard store orders route links.
dashboardStoreOrdersLinks :: DashboardStoreOrdersRoutes (AsLink Link)
dashboardStoreOrdersLinks = dashboardStoreLinks.orders

-- | Public storefront route links.
storeLinks :: StoreRoutes (AsLink Link)
storeLinks = apiLinks.store

-- | Store API route links.
storeApiLinks :: StoreApiRoutes (AsLink Link)
storeApiLinks = apiLinks.storeApi
