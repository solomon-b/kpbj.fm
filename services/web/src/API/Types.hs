{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}

module API.Types
  ( -- * API Type
    API,

    -- * Route Records
    Routes (..),
    BlogRoutes (..),
    EventsRoutes (..),
    ShowsRoutes (..),
    ShowBlogRoutes (..),
    ShowEpisodesRoutes (..),
    UserRoutes (..),
    InviteRoutes (..),
    DashboardRoutes (..),
    DashboardAdminRoutes (..),
    DashboardAirBreaksRoutes (..),
    DashboardEventsRoutes (..),
    DashboardStationBlogRoutes (..),
    DashboardStationIdsRoutes (..),
    DashboardEphemeralUploadsRoutes (..),
    DashboardShowsRoutes (..),
    DashboardShowEpisodesRoutes (..),
    DashboardShowBlogRoutes (..),
    DashboardShowPromosRoutes (..),
    DashboardUsersRoutes (..),
    DashboardInvitationsRoutes (..),
    DashboardNewsletterSubscribersRoutes (..),
    DashboardNotificationsRoutes (..),
    DashboardPsasRoutes (..),
    DashboardAnnouncementsRoutes (..),
    DashboardPromosRoutes (..),
    DashboardUnderwritingRoutes (..),
    DashboardUnderwritersRoutes (..),
    DashboardSitePagesRoutes (..),
    DashboardStreamStatusRoutes (..),
    DashboardAnalyticsRoutes (..),
    DashboardStoreRoutes (..),
    DashboardStoreProductsRoutes (..),
    DashboardStoreSettingsRoutes (..),
    DashboardStoreOrdersRoutes (..),
    StoreRoutes (..),
    StoreApiRoutes (..),
    WebhookRoutes (..),
    UploadRoutes (..),
    PlayoutRoutes (..),
    AnalyticsRoutes (..),
  )
where

--------------------------------------------------------------------------------

import API.About.Get.Route qualified as About.Get
import API.Analytics.EpisodePlay.Post.Route qualified as Analytics.EpisodePlay.Post
import API.Archive.Get.Route qualified as Archive.Get
import API.Blog.Get.Route qualified as Blog.Get
import API.Blog.Post.Get.Route qualified as Blog.Post.Get
import API.Dashboard.AirBreaks.Announcements.Get.Route qualified as Dashboard.AirBreaks.Announcements.Get
import API.Dashboard.AirBreaks.Announcements.Id.Delete.Route qualified as Dashboard.AirBreaks.Announcements.Id.Delete
import API.Dashboard.AirBreaks.Announcements.Id.Edit.Get.Route qualified as Dashboard.AirBreaks.Announcements.Id.Edit.Get
import API.Dashboard.AirBreaks.Announcements.Id.Edit.Post.Route qualified as Dashboard.AirBreaks.Announcements.Id.Edit.Post
import API.Dashboard.AirBreaks.Announcements.New.Get.Route qualified as Dashboard.AirBreaks.Announcements.New.Get
import API.Dashboard.AirBreaks.Announcements.New.Post.Route qualified as Dashboard.AirBreaks.Announcements.New.Post
import API.Dashboard.AirBreaks.Plan.Get.Route qualified as Dashboard.AirBreaks.Plan.Get
import API.Dashboard.AirBreaks.Promos.Get.Route qualified as Dashboard.AirBreaks.Promos.Get
import API.Dashboard.AirBreaks.Promos.Id.Approve.Post.Route qualified as Dashboard.AirBreaks.Promos.Id.Approve.Post
import API.Dashboard.AirBreaks.Promos.Id.Delete.Route qualified as Dashboard.AirBreaks.Promos.Id.Delete
import API.Dashboard.AirBreaks.Promos.Id.Reject.Post.Route qualified as Dashboard.AirBreaks.Promos.Id.Reject.Post
import API.Dashboard.AirBreaks.Psas.Get.Route qualified as Dashboard.AirBreaks.Psas.Get
import API.Dashboard.AirBreaks.Psas.Id.Delete.Route qualified as Dashboard.AirBreaks.Psas.Id.Delete
import API.Dashboard.AirBreaks.Psas.Id.Edit.Get.Route qualified as Dashboard.AirBreaks.Psas.Id.Edit.Get
import API.Dashboard.AirBreaks.Psas.Id.Edit.Post.Route qualified as Dashboard.AirBreaks.Psas.Id.Edit.Post
import API.Dashboard.AirBreaks.Psas.New.Get.Route qualified as Dashboard.AirBreaks.Psas.New.Get
import API.Dashboard.AirBreaks.Psas.New.Post.Route qualified as Dashboard.AirBreaks.Psas.New.Post
import API.Dashboard.AirBreaks.StationIds.Get.Route qualified as Dashboard.AirBreaks.StationIds.Get
import API.Dashboard.AirBreaks.StationIds.Id.Delete.Route qualified as Dashboard.AirBreaks.StationIds.Id.Delete
import API.Dashboard.AirBreaks.StationIds.New.Get.Route qualified as Dashboard.AirBreaks.StationIds.New.Get
import API.Dashboard.AirBreaks.StationIds.New.Post.Route qualified as Dashboard.AirBreaks.StationIds.New.Post
import API.Dashboard.AirBreaks.Timeline.Get.Route qualified as Dashboard.AirBreaks.Timeline.Get
import API.Dashboard.AirBreaks.Underwriters.Get.Route qualified as Dashboard.AirBreaks.Underwriters.Get
import API.Dashboard.AirBreaks.Underwriters.Id.Edit.Post.Route qualified as Dashboard.AirBreaks.Underwriters.Id.Edit.Post
import API.Dashboard.AirBreaks.Underwriters.New.Post.Route qualified as Dashboard.AirBreaks.Underwriters.New.Post
import API.Dashboard.AirBreaks.Underwriting.Delivery.Get.Route qualified as Dashboard.AirBreaks.Underwriting.Delivery.Get
import API.Dashboard.AirBreaks.Underwriting.Get.Route qualified as Dashboard.AirBreaks.Underwriting.Get
import API.Dashboard.AirBreaks.Underwriting.Id.Delete.Route qualified as Dashboard.AirBreaks.Underwriting.Id.Delete
import API.Dashboard.AirBreaks.Underwriting.Id.Edit.Get.Route qualified as Dashboard.AirBreaks.Underwriting.Id.Edit.Get
import API.Dashboard.AirBreaks.Underwriting.Id.Edit.Post.Route qualified as Dashboard.AirBreaks.Underwriting.Id.Edit.Post
import API.Dashboard.AirBreaks.Underwriting.New.Get.Route qualified as Dashboard.AirBreaks.Underwriting.New.Get
import API.Dashboard.AirBreaks.Underwriting.New.Post.Route qualified as Dashboard.AirBreaks.Underwriting.New.Post
import API.Dashboard.Analytics.Get.Route qualified as Dashboard.Analytics.Get
import API.Dashboard.CurrentShow.Get.Route qualified as Dashboard.CurrentShow.Get
import API.Dashboard.EmailSends.Get.Route qualified as Dashboard.EmailSends.Get
import API.Dashboard.EphemeralUploads.Get.Route qualified as Dashboard.EphemeralUploads.Get
import API.Dashboard.EphemeralUploads.Id.Delete.Route qualified as Dashboard.EphemeralUploads.Id.Delete
import API.Dashboard.EphemeralUploads.Id.Edit.Get.Route qualified as Dashboard.EphemeralUploads.Id.Edit.Get
import API.Dashboard.EphemeralUploads.Id.Edit.Post.Route qualified as Dashboard.EphemeralUploads.Id.Edit.Post
import API.Dashboard.EphemeralUploads.Id.Flag.Post.Route qualified as Dashboard.EphemeralUploads.Id.Flag.Post
import API.Dashboard.EphemeralUploads.Id.Unflag.Post.Route qualified as Dashboard.EphemeralUploads.Id.Unflag.Post
import API.Dashboard.EphemeralUploads.New.Get.Route qualified as Dashboard.EphemeralUploads.New.Get
import API.Dashboard.EphemeralUploads.New.Post.Route qualified as Dashboard.EphemeralUploads.New.Post
import API.Dashboard.Episodes.Redirect.Route qualified as Dashboard.Episodes.Redirect
import API.Dashboard.Events.Get.Route qualified as Dashboard.Events.Get
import API.Dashboard.Events.New.Get.Route qualified as Dashboard.Events.New.Get
import API.Dashboard.Events.New.Post.Route qualified as Dashboard.Events.New.Post
import API.Dashboard.Events.Slug.Delete.Route qualified as Dashboard.Events.Slug.Delete
import API.Dashboard.Events.Slug.Edit.Get.Route qualified as Dashboard.Events.Slug.Edit.Get
import API.Dashboard.Events.Slug.Edit.Post.Route qualified as Dashboard.Events.Slug.Edit.Post
import API.Dashboard.Events.Slug.Feature.Post.Route qualified as Dashboard.Events.Slug.Feature.Post
import API.Dashboard.Events.Slug.Get.Route qualified as Dashboard.Events.Slug.Get
import API.Dashboard.Get.Route qualified as Dashboard.Get
import API.Dashboard.Invitations.Delete.Route qualified as Dashboard.Invitations.Delete
import API.Dashboard.Invitations.Get.Route qualified as Dashboard.Invitations.Get
import API.Dashboard.Invitations.Id.Edit.Get.Route qualified as Dashboard.Invitations.Id.Edit.Get
import API.Dashboard.Invitations.Id.Edit.Post.Route qualified as Dashboard.Invitations.Id.Edit.Post
import API.Dashboard.Invitations.Id.Resend.Post.Route qualified as Dashboard.Invitations.Id.Resend.Post
import API.Dashboard.Invitations.New.Get.Route qualified as Dashboard.Invitations.New.Get
import API.Dashboard.Invitations.New.Post.Route qualified as Dashboard.Invitations.New.Post
import API.Dashboard.Invitations.Regenerate.Route qualified as Dashboard.Invitations.Regenerate
import API.Dashboard.MissingEpisodes.Get.Route qualified as Dashboard.MissingEpisodes.Get
import API.Dashboard.NewsletterSubscribers.Bulk.Get.Route qualified as Dashboard.NewsletterSubscribers.Bulk.Get
import API.Dashboard.NewsletterSubscribers.Bulk.Post.Route qualified as Dashboard.NewsletterSubscribers.Bulk.Post
import API.Dashboard.NewsletterSubscribers.Delete.Route qualified as Dashboard.NewsletterSubscribers.Delete
import API.Dashboard.NewsletterSubscribers.Get.Route qualified as Dashboard.NewsletterSubscribers.Get
import API.Dashboard.Notifications.Get.Route qualified as Dashboard.Notifications.Get
import API.Dashboard.Notifications.Id.Close.Post.Route qualified as Dashboard.Notifications.Id.Close.Post
import API.Dashboard.Notifications.Id.Get.Route qualified as Dashboard.Notifications.Id.Get
import API.Dashboard.Notifications.Id.Read.Post.Route qualified as Dashboard.Notifications.Id.Read.Post
import API.Dashboard.Notifications.New.Get.Route qualified as Dashboard.Notifications.New.Get
import API.Dashboard.Notifications.New.Post.Route qualified as Dashboard.Notifications.New.Post
import API.Dashboard.Notifications.ReadAll.Post.Route qualified as Dashboard.Notifications.ReadAll.Post
import API.Dashboard.Notifications.Status.Get.Route qualified as Dashboard.Notifications.Status.Get
import API.Dashboard.Profile.Edit.Get.Route qualified as Dashboard.Profile.Edit.Get
import API.Dashboard.Profile.Edit.Post.Route qualified as Dashboard.Profile.Edit.Post
import API.Dashboard.Shows.Get.Route qualified as Dashboard.Shows.Get
import API.Dashboard.Shows.New.Get.Route qualified as Dashboard.Shows.New.Get
import API.Dashboard.Shows.New.Post.Route qualified as Dashboard.Shows.New.Post
import API.Dashboard.Shows.Slug.Blog.Get.Route qualified as Dashboard.Shows.Slug.Blog.Get
import API.Dashboard.Shows.Slug.Blog.Id.Delete.Route qualified as Dashboard.Shows.Slug.Blog.Id.Delete
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Route qualified as Dashboard.Shows.Slug.Blog.Id.Edit.Get
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Route qualified as Dashboard.Shows.Slug.Blog.Id.Edit.Post
import API.Dashboard.Shows.Slug.Blog.Id.Get.Route qualified as Dashboard.Shows.Slug.Blog.Id.Get
import API.Dashboard.Shows.Slug.Blog.New.Get.Route qualified as Dashboard.Shows.Slug.Blog.New.Get
import API.Dashboard.Shows.Slug.Blog.New.Post.Route qualified as Dashboard.Shows.Slug.Blog.New.Post
import API.Dashboard.Shows.Slug.Delete.Route qualified as Dashboard.Shows.Slug.Delete
import API.Dashboard.Shows.Slug.Edit.Get.Route qualified as Dashboard.Shows.Slug.Edit.Get
import API.Dashboard.Shows.Slug.Edit.Post.Route qualified as Dashboard.Shows.Slug.Edit.Post
import API.Dashboard.Shows.Slug.Episodes.Get.Route qualified as Dashboard.Shows.Slug.Episodes.Get
import API.Dashboard.Shows.Slug.Episodes.New.Get.Route qualified as Dashboard.Shows.Slug.Episodes.New.Get
import API.Dashboard.Shows.Slug.Episodes.New.Post.Route qualified as Dashboard.Shows.Slug.Episodes.New.Post
import API.Dashboard.Shows.Slug.Episodes.Number.Delete.Route qualified as Dashboard.Shows.Slug.Episodes.Number.Delete
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Route qualified as Dashboard.Shows.Slug.Episodes.Number.Edit.Get
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Post.Route qualified as Dashboard.Shows.Slug.Episodes.Number.Edit.Post
import API.Dashboard.Shows.Slug.Episodes.Number.Get.Route qualified as Dashboard.Shows.Slug.Episodes.Number.Get
import API.Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post.Route qualified as Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post
import API.Dashboard.Shows.Slug.Get.Route qualified as Dashboard.Shows.Slug.Get
import API.Dashboard.Shows.Slug.Promos.Get.Route qualified as Dashboard.Shows.Slug.Promos.Get
import API.Dashboard.Shows.Slug.Promos.Id.Delete.Route qualified as Dashboard.Shows.Slug.Promos.Id.Delete
import API.Dashboard.Shows.Slug.Promos.New.Post.Route qualified as Dashboard.Shows.Slug.Promos.New.Post
import API.Dashboard.Shows.Slug.Restore.Post.Route qualified as Dashboard.Shows.Slug.Restore.Post
import API.Dashboard.SitePages.Get.Route qualified as Dashboard.SitePages.Get
import API.Dashboard.SitePages.Slug.Edit.Get.Route qualified as Dashboard.SitePages.Slug.Edit.Get
import API.Dashboard.SitePages.Slug.Edit.Post.Route qualified as Dashboard.SitePages.Slug.Edit.Post
import API.Dashboard.SitePages.Slug.History.Get.Route qualified as Dashboard.SitePages.Slug.History.Get
import API.Dashboard.SitePages.Slug.Revisions.Id.Get.Route qualified as Dashboard.SitePages.Slug.Revisions.Id.Get
import API.Dashboard.SitePages.Slug.Revisions.Id.Restore.Post.Route qualified as Dashboard.SitePages.Slug.Revisions.Id.Restore.Post
import API.Dashboard.StationBlog.Get.Route qualified as Dashboard.StationBlog.Get
import API.Dashboard.StationBlog.New.Get.Route qualified as Dashboard.StationBlog.New.Get
import API.Dashboard.StationBlog.New.Post.Route qualified as Dashboard.StationBlog.New.Post
import API.Dashboard.StationBlog.Slug.Delete.Route qualified as Dashboard.StationBlog.Slug.Delete
import API.Dashboard.StationBlog.Slug.Edit.Get.Route qualified as Dashboard.StationBlog.Slug.Edit.Get
import API.Dashboard.StationBlog.Slug.Edit.Post.Route qualified as Dashboard.StationBlog.Slug.Edit.Post
import API.Dashboard.StationBlog.Slug.Get.Route qualified as Dashboard.StationBlog.Slug.Get
import API.Dashboard.Store.Orders.Get.Route qualified as Dashboard.Store.Orders.Get
import API.Dashboard.Store.Orders.Id.Get.Route qualified as Dashboard.Store.Orders.Id.Get
import API.Dashboard.Store.Orders.Id.Label.Post.Route qualified as Dashboard.Store.Orders.Id.Label.Post
import API.Dashboard.Store.Orders.Id.Notes.Post.Route qualified as Dashboard.Store.Orders.Id.Notes.Post
import API.Dashboard.Store.Orders.Id.Status.Post.Route qualified as Dashboard.Store.Orders.Id.Status.Post
import API.Dashboard.Store.Products.Create.Post.Route qualified as Dashboard.Store.Products.Create.Post
import API.Dashboard.Store.Products.Get.Route qualified as Dashboard.Store.Products.Get
import API.Dashboard.Store.Products.Id.Deactivate.Post.Route qualified as Dashboard.Store.Products.Id.Deactivate.Post
import API.Dashboard.Store.Products.Id.Edit.Get.Route qualified as Dashboard.Store.Products.Id.Edit.Get
import API.Dashboard.Store.Products.Id.Edit.Post.Route qualified as Dashboard.Store.Products.Id.Edit.Post
import API.Dashboard.Store.Products.Id.Get.Route qualified as Dashboard.Store.Products.Id.Get
import API.Dashboard.Store.Settings.Get.Route qualified as Dashboard.Store.Settings.Get
import API.Dashboard.Store.Settings.Post.Route qualified as Dashboard.Store.Settings.Post
import API.Dashboard.StreamStatus.Get.Route qualified as Dashboard.StreamStatus.Get
import API.Dashboard.StreamStatus.Restart.Icecast.Post.Route qualified as Dashboard.StreamStatus.Restart.Icecast.Post
import API.Dashboard.StreamStatus.Restart.Liquidsoap.Post.Route qualified as Dashboard.StreamStatus.Restart.Liquidsoap.Post
import API.Dashboard.StreamStatus.StartStream.Post.Route qualified as Dashboard.StreamStatus.StartStream.Post
import API.Dashboard.StreamStatus.StopStream.Post.Route qualified as Dashboard.StreamStatus.StopStream.Post
import API.Dashboard.Users.Delete.Route qualified as Dashboard.Users.Delete
import API.Dashboard.Users.Detail.Get.Route qualified as Dashboard.Users.Detail.Get
import API.Dashboard.Users.Edit.Get.Route qualified as Dashboard.Users.Edit.Get
import API.Dashboard.Users.Edit.Post.Route qualified as Dashboard.Users.Edit.Post
import API.Dashboard.Users.Get.Route qualified as Dashboard.Users.Get
import API.Dashboard.Users.ResetPassword.Post.Route qualified as Dashboard.Users.ResetPassword.Post
import API.Dashboard.Users.Suspend.Post.Route qualified as Dashboard.Users.Suspend.Post
import API.Dashboard.Users.Unsuspend.Post.Route qualified as Dashboard.Users.Unsuspend.Post
import API.Debug.Version.Get.Route qualified as Debug.Version.Get
import API.Donate.Get.Route qualified as Donate.Get
import API.Events.Event.Get.Route qualified as Events.Event.Get
import API.Events.Get.Route qualified as Events.Get
import API.Feed.Get.Route qualified as Feed.Get
import API.Get.Route qualified as Root.Get
import API.Invite.Token.Get.Route qualified as Invite.Token.Get
import API.Invite.Token.Post.Route qualified as Invite.Token.Post
import API.Media.Get.Route qualified as Media.Get
import API.Newsletter.Subscribe.Post.Route qualified as Newsletter.Subscribe.Post
import API.Playout.Now.Get.Route qualified as Playout.Now.Get
import API.Playout.Played.Post.Route qualified as Playout.Played.Post
import API.PrivacyPolicy.Get.Route qualified as PrivacyPolicy.Get
import API.Schedule.Get.Route qualified as Schedule
import API.Shows.Get.Route qualified as Shows.Get
import API.Shows.Slug.Blog.Get.Route qualified as Show.Blog.Get
import API.Shows.Slug.Blog.Post.Get.Route qualified as Show.Blog.Post.Get
import API.Shows.Slug.Episode.Get.Route qualified as Episodes.Get
import API.Shows.Slug.Feed.Get.Route qualified as Show.Feed.Get
import API.Shows.Slug.Get.Route qualified as Show.Get
import API.Static.Get.Route qualified as Static.Get
import API.Store.Cart.Get.Route qualified as Store.Cart.Get
import API.Store.Cart.Validate.Post.Route qualified as Store.Cart.Validate.Post
import API.Store.Checkout.CreateSession.Post.Route qualified as Store.Checkout.CreateSession.Post
import API.Store.Checkout.Get.Route qualified as Store.Checkout.Get
import API.Store.List.Get.Route qualified as Store.List.Get
import API.Store.Orders.Confirmation.Get.Route qualified as Store.Orders.Confirmation.Get
import API.Store.Products.Slug.Get.Route qualified as Store.Products.Slug.Get
import API.Store.ShippingRates.Post.Route qualified as Store.ShippingRates.Post
import API.Stream.NowPlaying.Get.Route qualified as Stream.NowPlaying.Get
import API.TermsOfService.Get.Route qualified as TermsOfService.Get
import API.Uploads.Audio.Post.Route qualified as Uploads.Audio.Post
import API.User.ForgotPassword.Get.Route qualified as User.ForgotPassword.Get
import API.User.ForgotPassword.Post.Route qualified as User.ForgotPassword.Post
import API.User.Login.Get.Route qualified as User.Login.Get
import API.User.Login.Post.Route qualified as User.Login.Post
import API.User.Logout.Get.Route qualified as User.Logout.Get
import API.User.Logout.Post.Route qualified as User.Logout.Post
import API.User.Register.Get.Route qualified as User.Register.Get
import API.User.Register.Post.Route qualified as User.Register.Post
import API.User.ResetPassword.Get.Route qualified as User.ResetPassword.Get
import API.User.ResetPassword.Post.Route qualified as User.ResetPassword.Post
import API.User.VerifyEmail.Get.Route qualified as User.VerifyEmail.Get
import API.User.VerifyEmailResend.Post.Route qualified as User.VerifyEmailResend.Post
import API.User.VerifyEmailSent.Get.Route qualified as User.VerifyEmailSent.Get
import API.Webhooks.Mailchimp.Get.Route qualified as Webhooks.Mailchimp.Get
import API.Webhooks.Mailchimp.Post.Route qualified as Webhooks.Mailchimp.Post
import API.Webhooks.Stripe.Post.Route qualified as Webhooks.Stripe.Post
import GHC.Generics (Generic)
import Servant (NamedRoutes, (:-))

--------------------------------------------------------------------------------

type API = NamedRoutes Routes

-- | Top-level API routes for KPBJ 95.9FM website.
--
-- Includes standalone public pages and nested route groups for blog, events,
-- shows, user authentication, and the admin dashboard.
data Routes mode = Routes
  { -- | @GET /@ - Home page
    rootGet :: mode :- Root.Get.Route,
    -- | @GET /static/:filename@ - Embedded static assets
    staticGet :: mode :- Static.Get.Route,
    -- | @GET /media@ - Media file serving
    mediaGet :: mode :- Media.Get.Route,
    -- | @GET /about@ - About page
    aboutGet :: mode :- About.Get.Route,
    -- | @GET /archive@ - Episode archive across all shows
    archiveGet :: mode :- Archive.Get.Route,
    -- | @GET /feed.xml@ - Station RSS feed of episodes from every show
    feedGet :: mode :- Feed.Get.Route,
    -- | @GET /donate@ - Donation page
    donateGet :: mode :- Donate.Get.Route,
    -- | @GET /privacy-policy@ - Privacy policy page
    privacyPolicyGet :: mode :- PrivacyPolicy.Get.Route,
    -- | @GET /terms-of-service@ - Terms of service page
    termsOfServiceGet :: mode :- TermsOfService.Get.Route,
    -- | @/blog/...@ - Blog routes
    blog :: mode :- NamedRoutes BlogRoutes,
    -- | @/events/...@ - Events routes
    events :: mode :- NamedRoutes EventsRoutes,
    -- | @/schedule/...@ - Schedule Route
    schedule :: mode :- Schedule.Route,
    -- | @/shows/...@ - Shows routes
    shows :: mode :- NamedRoutes ShowsRoutes,
    -- | @/user/...@ - User authentication routes
    user :: mode :- NamedRoutes UserRoutes,
    -- | @/invite/...@ - Host invitation onboarding routes
    invite :: mode :- NamedRoutes InviteRoutes,
    -- | @/dashboard/...@ - Admin dashboard routes
    dashboard :: mode :- NamedRoutes DashboardRoutes,
    -- | @/api/uploads/...@ - Staged file upload API routes
    uploads :: mode :- NamedRoutes UploadRoutes,
    -- | @/api/playout/...@ - Playout API routes for Liquidsoap
    playout :: mode :- NamedRoutes PlayoutRoutes,
    -- | @/api/analytics/...@ - Analytics API routes
    analytics :: mode :- NamedRoutes AnalyticsRoutes,
    -- | @/store/...@ - Public storefront routes
    store :: mode :- NamedRoutes StoreRoutes,
    -- | @/api/store/...@ - Store API routes
    storeApi :: mode :- NamedRoutes StoreApiRoutes,
    -- | @/api/webhooks/...@ - Webhook routes
    webhooks :: mode :- NamedRoutes WebhookRoutes,
    -- | @GET /api/stream/now-playing@ - What the stream plays now, for the top player
    streamNowPlaying :: mode :- Stream.NowPlaying.Get.Route,
    -- | @POST /api/newsletter/subscribe@ - Newsletter signup
    newsletterSubscribePost :: mode :- Newsletter.Subscribe.Post.Route,
    -- | @GET /debug/version@ - Version info for debugging
    debugVersion :: mode :- Debug.Version.Get.Route
  }
  deriving stock (Generic)

-- | Station blog routes under @/blog@.
--
-- Provides listing and detail views for official KPBJ station blog posts.
data BlogRoutes mode = BlogRoutes
  { -- | @GET /blog@ - Blog listing with pagination and search
    list :: mode :- Blog.Get.Route,
    -- | @GET /blog/:id/:slug@ - Blog post detail (canonical URL with slug)
    postWithSlug :: mode :- Blog.Post.Get.RouteWithSlug,
    -- | @GET /blog/:id@ - Blog post detail (redirects to canonical URL)
    postWithoutSlug :: mode :- Blog.Post.Get.RouteWithoutSlug
  }
  deriving stock (Generic)

-- | Community events routes under @/events@.
--
-- Provides calendar views and detail pages for community events.
data EventsRoutes mode = EventsRoutes
  { -- | @GET /events@ - Events calendar with week/month/list views
    list :: mode :- Events.Get.Route,
    -- | @GET /events/:id/:slug@ - Event detail (canonical URL with slug)
    detailWithSlug :: mode :- Events.Event.Get.RouteWithSlug,
    -- | @GET /events/:id@ - Event detail (redirects to canonical URL)
    detailWithoutSlug :: mode :- Events.Event.Get.RouteWithoutSlug
  }
  deriving stock (Generic)

-- | Radio shows routes under @/shows@.
--
-- Includes show listings, individual show pages, and nested routes
-- for show-specific blog posts and episodes.
data ShowsRoutes mode = ShowsRoutes
  { -- | @GET /shows@ - Shows listing with tag and status filtering
    list :: mode :- Shows.Get.Route,
    -- | @GET /shows/:slug@ - Individual show page
    detail :: mode :- Show.Get.Route,
    -- | @GET /shows/:slug/feed.xml@ - RSS feed of the show's episodes
    feed :: mode :- Show.Feed.Get.Route,
    -- | @/shows/:slug/blog/...@ - Show-specific blog routes
    blog :: mode :- NamedRoutes ShowBlogRoutes,
    -- | @/shows/:slug/episodes/...@ - Show episode routes
    episodes :: mode :- NamedRoutes ShowEpisodesRoutes
  }
  deriving stock (Generic)

-- | Show-specific blog routes under @/shows/:showSlug/blog@.
--
-- Read-only public routes for viewing show blog posts.
-- Blog management (create/edit/delete) is handled in the dashboard.
data ShowBlogRoutes mode = ShowBlogRoutes
  { -- | @GET /shows/:showSlug/blog@ - Show blog listing
    list :: mode :- Show.Blog.Get.Route,
    -- | @GET /shows/:showSlug/blog/:id/:slug@ - Blog post detail (canonical)
    postWithSlug :: mode :- Show.Blog.Post.Get.RouteWithSlug,
    -- | @GET /shows/:showSlug/blog/:id@ - Blog post detail (redirects)
    postWithoutSlug :: mode :- Show.Blog.Post.Get.RouteWithoutSlug
  }
  deriving stock (Generic)

-- | Show episode routes under @/shows/:showSlug/episodes@.
--
-- Public view routes for show episodes.
-- Episode management (create/edit/delete/publish) is handled in the Dashboard.
newtype ShowEpisodesRoutes mode = ShowEpisodesRoutes
  { -- | @GET /shows/:showSlug/episodes/:episodeNumber@ - Episode detail
    detail :: mode :- Episodes.Get.Route
  }
  deriving stock (Generic)

-- | User authentication routes under @/user@.
--
-- Handles login, logout, registration, email verification, and password reset flows.
data UserRoutes mode = UserRoutes
  { -- | @GET /user/login@ - Login page
    loginGet :: mode :- User.Login.Get.Route,
    -- | @POST /user/login@ - Process login credentials
    loginPost :: mode :- User.Login.Post.Route,
    -- | @GET /user/logout@ - Logout confirmation page
    logoutGet :: mode :- User.Logout.Get.Route,
    -- | @POST /user/logout@ - Process logout
    logoutPost :: mode :- User.Logout.Post.Route,
    -- | @GET /user/register@ - Registration page
    registerGet :: mode :- User.Register.Get.Route,
    -- | @POST /user/register@ - Process registration
    registerPost :: mode :- User.Register.Post.Route,
    -- | @GET /user/verify-email@ - Verify email via token
    verifyEmailGet :: mode :- User.VerifyEmail.Get.Route,
    -- | @GET /user/verify-email/sent@ - "Check your email" page
    verifyEmailSentGet :: mode :- User.VerifyEmailSent.Get.Route,
    -- | @POST /user/verify-email/resend@ - Resend verification email
    verifyEmailResendPost :: mode :- User.VerifyEmailResend.Post.Route,
    -- | @GET /user/forgot-password@ - Forgot password page
    forgotPasswordGet :: mode :- User.ForgotPassword.Get.Route,
    -- | @POST /user/forgot-password@ - Process forgot password form
    forgotPasswordPost :: mode :- User.ForgotPassword.Post.Route,
    -- | @GET /user/reset-password@ - Reset password page (with token)
    resetPasswordGet :: mode :- User.ResetPassword.Get.Route,
    -- | @POST /user/reset-password@ - Process password reset form
    resetPasswordPost :: mode :- User.ResetPassword.Post.Route
  }
  deriving stock (Generic)

-- | Host invitation onboarding routes under @/invite@.
--
-- Public routes for new hosts to accept invitations and create their accounts.
data InviteRoutes mode = InviteRoutes
  { -- | @GET /invite/:token@ - Onboarding form for a host invitation
    onboardGet :: mode :- Invite.Token.Get.Route,
    -- | @POST /invite/:token@ - Process onboarding form submission
    onboardPost :: mode :- Invite.Token.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard routes under @/dashboard@.
--
-- Provides management interfaces for episodes, blogs, events, shows, and users.
-- Access is restricted based on user roles.
data DashboardRoutes mode = DashboardRoutes
  { -- | @GET /dashboard@ - Dashboard home with stats and recent activity
    home :: mode :- Dashboard.Get.Route,
    -- | @GET /dashboard/episodes@ - Redirect to episodes list
    episodesRedirect :: mode :- Dashboard.Episodes.Redirect.Route,
    -- | @GET /dashboard/current-show/:section@ - Redirect to a section of the current show
    currentShow :: mode :- Dashboard.CurrentShow.Get.Route,
    -- | @GET /dashboard/profile/edit@ - Edit own profile form
    profileEditGet :: mode :- Dashboard.Profile.Edit.Get.Route,
    -- | @POST /dashboard/profile/edit@ - Update own profile
    profileEditPost :: mode :- Dashboard.Profile.Edit.Post.Route,
    -- | Show routes under @/dashboard/shows@
    shows :: mode :- NamedRoutes DashboardShowsRoutes,
    -- | @/dashboard/ephemeral-uploads/...@ - Ephemeral upload management routes
    ephemeralUploads :: mode :- NamedRoutes DashboardEphemeralUploadsRoutes,
    -- | Admin-only dashboard routes (station blog, users)
    admin :: mode :- NamedRoutes DashboardAdminRoutes,
    -- | Air break routes under @/dashboard/air-breaks@
    airBreaks :: mode :- NamedRoutes DashboardAirBreaksRoutes,
    -- | Notification routes under @/dashboard/notifications@
    notifications :: mode :- NamedRoutes DashboardNotificationsRoutes
  }
  deriving stock (Generic)

-- | Notification routes under @/dashboard/notifications@.
--
-- Most routes admit a Host and the roles above it. 'newGet' and 'newPost'
-- admit Staff and Admin. 'status' has no gate and checks the session itself.
-- A route with an id answers "not found" when the user is not a recipient of
-- the notification. A @GET@ route with a fixed path comes before 'open', so
-- the capture does not take that path.
data DashboardNotificationsRoutes mode = DashboardNotificationsRoutes
  { -- | @GET /dashboard/notifications@ - The inbox
    list :: mode :- Dashboard.Notifications.Get.Route,
    -- | @GET /dashboard/notifications/status@ - The unread count and the floats
    status :: mode :- Dashboard.Notifications.Status.Get.Route,
    -- | @GET /dashboard/notifications/new@ - The message form
    newGet :: mode :- Dashboard.Notifications.New.Get.Route,
    -- | @POST /dashboard/notifications/new@ - Send a message
    newPost :: mode :- Dashboard.Notifications.New.Post.Route,
    -- | @GET /dashboard/notifications/:notificationId@ - Open a notification
    open :: mode :- Dashboard.Notifications.Id.Get.Route,
    -- | @POST /dashboard/notifications/:notificationId/close@ - Close a float
    close :: mode :- Dashboard.Notifications.Id.Close.Post.Route,
    -- | @POST /dashboard/notifications/:notificationId/read@ - Mark one notification read
    markRead :: mode :- Dashboard.Notifications.Id.Read.Post.Route,
    -- | @POST /dashboard/notifications/read-all@ - Mark every notification read
    readAll :: mode :- Dashboard.Notifications.ReadAll.Post.Route
  }
  deriving stock (Generic)

-- | Air break dashboard routes under @/dashboard/air-breaks@.
--
-- This record only groups the routes. Each Route.hs spells out its full
-- path, like every other dashboard route. Each handler does its own
-- permission check. Hosts can use the station ID pages. The other pages
-- are for staff.
data DashboardAirBreaksRoutes mode = DashboardAirBreaksRoutes
  { -- | @GET /dashboard/air-breaks/timeline@ - Day timeline view
    timeline :: mode :- Dashboard.AirBreaks.Timeline.Get.Route,
    -- | @GET /dashboard/air-breaks/plan@ - Redirect to the day timeline
    plan :: mode :- Dashboard.AirBreaks.Plan.Get.Route,
    -- | @/dashboard/air-breaks/station-ids/...@ - Station ID management routes
    stationIds :: mode :- NamedRoutes DashboardStationIdsRoutes,
    -- | @/dashboard/air-breaks/psas/...@ - PSA management routes
    psas :: mode :- NamedRoutes DashboardPsasRoutes,
    -- | @/dashboard/air-breaks/announcements/...@ - Station announcement management routes
    announcements :: mode :- NamedRoutes DashboardAnnouncementsRoutes,
    -- | @/dashboard/air-breaks/promos/...@ - Show promo review routes
    promos :: mode :- NamedRoutes DashboardPromosRoutes,
    -- | @/dashboard/air-breaks/underwriting/...@ - Underwriting announcement management routes
    underwriting :: mode :- NamedRoutes DashboardUnderwritingRoutes,
    -- | @/dashboard/air-breaks/underwriters/...@ - Underwriter management routes
    underwriters :: mode :- NamedRoutes DashboardUnderwritersRoutes
  }
  deriving stock (Generic)

-- | Admin-only dashboard routes.
--
-- Routes for admins to manage station blog, events, users, and site pages.
data DashboardAdminRoutes mode = DashboardAdminRoutes
  { -- | @/dashboard/invitations/...@ - Host invitation management routes
    invitations :: mode :- NamedRoutes DashboardInvitationsRoutes,
    -- | @/dashboard/station-blog/...@ - Station blog management routes
    stationBlog :: mode :- NamedRoutes DashboardStationBlogRoutes,
    -- | @/dashboard/events/...@ - Event management routes
    events :: mode :- NamedRoutes DashboardEventsRoutes,
    -- | @/dashboard/users/...@ - User management routes
    users :: mode :- NamedRoutes DashboardUsersRoutes,
    -- | @/dashboard/site-pages/...@ - Site pages management routes
    sitePages :: mode :- NamedRoutes DashboardSitePagesRoutes,
    -- | @/dashboard/stream-status/...@ - Stream status routes
    streamStatus :: mode :- NamedRoutes DashboardStreamStatusRoutes,
    -- | @GET /dashboard/missing-episodes@ - Slots with no episode, and the hosts who miss slots
    missingEpisodes :: mode :- Dashboard.MissingEpisodes.Get.Route,
    -- | @GET /dashboard/email-sends@ - The emails that the app sent, with the result of each send
    emailSends :: mode :- Dashboard.EmailSends.Get.Route,
    -- | @/dashboard/analytics/...@ - Analytics dashboard routes
    analytics :: mode :- NamedRoutes DashboardAnalyticsRoutes,
    -- | @/dashboard/store/...@ - Store management routes
    store :: mode :- NamedRoutes DashboardStoreRoutes,
    -- | @/dashboard/newsletter-subscribers/...@ - Newsletter subscriber management routes
    newsletterSubscribers :: mode :- NamedRoutes DashboardNewsletterSubscribersRoutes
  }
  deriving stock (Generic)

-- | Dashboard underwriter routes under @/dashboard/air-breaks/underwriters@.
data DashboardUnderwritersRoutes mode = DashboardUnderwritersRoutes
  { -- | @GET /dashboard/air-breaks/underwriters@ - Underwriter list
    list :: mode :- Dashboard.AirBreaks.Underwriters.Get.Route,
    -- | @POST /dashboard/air-breaks/underwriters/new@ - Add an underwriter
    newPost :: mode :- Dashboard.AirBreaks.Underwriters.New.Post.Route,
    -- | @POST /dashboard/air-breaks/underwriters/:underwriter_id/edit@ - Rename an underwriter
    editPost :: mode :- Dashboard.AirBreaks.Underwriters.Id.Edit.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard PSA management routes under @/dashboard/air-breaks/psas@.
--
-- PSAs and underwriting announcements share one table and one playout rotation. They
-- are two route groups so each can carry its own permission gate.
data DashboardPsasRoutes mode = DashboardPsasRoutes
  { -- | @GET /dashboard/air-breaks/psas@ - PSA list
    list :: mode :- Dashboard.AirBreaks.Psas.Get.Route,
    -- | @GET /dashboard/air-breaks/psas/new@ - New PSA form
    newGet :: mode :- Dashboard.AirBreaks.Psas.New.Get.Route,
    -- | @POST /dashboard/air-breaks/psas/new@ - Create PSA
    newPost :: mode :- Dashboard.AirBreaks.Psas.New.Post.Route,
    -- | @GET /dashboard/air-breaks/psas/:psa_id/edit@ - Edit PSA form
    editGet :: mode :- Dashboard.AirBreaks.Psas.Id.Edit.Get.Route,
    -- | @POST /dashboard/air-breaks/psas/:psa_id/edit@ - Update PSA
    editPost :: mode :- Dashboard.AirBreaks.Psas.Id.Edit.Post.Route,
    -- | @DELETE /dashboard/air-breaks/psas/:psa_id@ - Delete PSA
    delete :: mode :- Dashboard.AirBreaks.Psas.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard station announcement routes under @/dashboard/air-breaks/announcements@.
--
-- Announcements share the PSA handlers. Only the section value differs.
data DashboardAnnouncementsRoutes mode = DashboardAnnouncementsRoutes
  { -- | @GET /dashboard/air-breaks/announcements@ - Announcement list
    list :: mode :- Dashboard.AirBreaks.Announcements.Get.Route,
    -- | @GET /dashboard/air-breaks/announcements/new@ - New announcement form
    newGet :: mode :- Dashboard.AirBreaks.Announcements.New.Get.Route,
    -- | @POST /dashboard/air-breaks/announcements/new@ - Create announcement
    newPost :: mode :- Dashboard.AirBreaks.Announcements.New.Post.Route,
    -- | @GET /dashboard/air-breaks/announcements/:announcement_id/edit@ - Edit announcement form
    editGet :: mode :- Dashboard.AirBreaks.Announcements.Id.Edit.Get.Route,
    -- | @POST /dashboard/air-breaks/announcements/:announcement_id/edit@ - Update announcement
    editPost :: mode :- Dashboard.AirBreaks.Announcements.Id.Edit.Post.Route,
    -- | @DELETE /dashboard/air-breaks/announcements/:announcement_id@ - Delete announcement
    delete :: mode :- Dashboard.AirBreaks.Announcements.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard show promo review routes under @/dashboard/air-breaks/promos@.
--
-- Staff approve or reject the promos that hosts submit.
data DashboardPromosRoutes mode = DashboardPromosRoutes
  { -- | @GET /dashboard/air-breaks/promos@ - Promos from every show, pending first
    list :: mode :- Dashboard.AirBreaks.Promos.Get.Route,
    -- | @POST /dashboard/air-breaks/promos/:promo_id/approve@ - Approve a pending promo
    approvePost :: mode :- Dashboard.AirBreaks.Promos.Id.Approve.Post.Route,
    -- | @POST /dashboard/air-breaks/promos/:promo_id/reject@ - Reject a pending promo with a note
    rejectPost :: mode :- Dashboard.AirBreaks.Promos.Id.Reject.Post.Route,
    -- | @DELETE /dashboard/air-breaks/promos/:promo_id@ - Delete a promo
    delete :: mode :- Dashboard.AirBreaks.Promos.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard underwriting announcement routes under @/dashboard/air-breaks/underwriting@.
data DashboardUnderwritingRoutes mode = DashboardUnderwritingRoutes
  { -- | @GET /dashboard/air-breaks/underwriting/delivery@ - Delivery report
    delivery :: mode :- Dashboard.AirBreaks.Underwriting.Delivery.Get.Route,
    -- | @GET /dashboard/air-breaks/underwriting@ - Underwriting list
    list :: mode :- Dashboard.AirBreaks.Underwriting.Get.Route,
    -- | @GET /dashboard/air-breaks/underwriting/new@ - New underwriting form
    newGet :: mode :- Dashboard.AirBreaks.Underwriting.New.Get.Route,
    -- | @POST /dashboard/air-breaks/underwriting/new@ - Create underwriting
    newPost :: mode :- Dashboard.AirBreaks.Underwriting.New.Post.Route,
    -- | @GET /dashboard/air-breaks/underwriting/:underwriting_id/edit@ - Edit underwriting form
    editGet :: mode :- Dashboard.AirBreaks.Underwriting.Id.Edit.Get.Route,
    -- | @POST /dashboard/air-breaks/underwriting/:underwriting_id/edit@ - Update underwriting
    editPost :: mode :- Dashboard.AirBreaks.Underwriting.Id.Edit.Post.Route,
    -- | @DELETE /dashboard/air-breaks/underwriting/:underwriting_id@ - Delete underwriting
    delete :: mode :- Dashboard.AirBreaks.Underwriting.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard episode management routes under @/dashboard/shows/:show_slug/episodes@.
data DashboardShowEpisodesRoutes mode = DashboardShowEpisodesRoutes
  { -- | @GET /dashboard/shows/:show_slug/episodes@ - Episode list for a show
    list :: mode :- Dashboard.Shows.Slug.Episodes.Get.Route,
    -- | @GET /dashboard/shows/:show_slug/episodes/new@ - New episode upload form
    newGet :: mode :- Dashboard.Shows.Slug.Episodes.New.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/episodes/new@ - Create new episode
    newPost :: mode :- Dashboard.Shows.Slug.Episodes.New.Post.Route,
    -- | @GET /dashboard/shows/:show_slug/episodes/:episode_number@ - Episode detail
    detail :: mode :- Dashboard.Shows.Slug.Episodes.Number.Get.Route,
    -- | @GET /dashboard/shows/:show_slug/episodes/:episode_number/edit@ - Edit episode form
    editGet :: mode :- Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/episodes/:episode_number/edit@ - Update episode
    editPost :: mode :- Dashboard.Shows.Slug.Episodes.Number.Edit.Post.Route,
    -- | @DELETE /dashboard/shows/:show_slug/episodes/:episode_number@ - Archive episode (staff only)
    delete :: mode :- Dashboard.Shows.Slug.Episodes.Number.Delete.Route,
    -- | @POST /dashboard/shows/:show_slug/episodes/:episode_number/unarchive@ - Restore episode (staff only)
    unarchive :: mode :- Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard show blog management routes under @/dashboard/shows/:show_slug/blog@.
--
-- Full CRUD operations for hosts to manage their show's blog posts.
data DashboardShowBlogRoutes mode = DashboardShowBlogRoutes
  { -- | @GET /dashboard/shows/:show_slug/blog@ - Blog post list for a show
    list :: mode :- Dashboard.Shows.Slug.Blog.Get.Route,
    -- | @GET /dashboard/shows/:show_slug/blog/:post_id@ - Blog post detail
    detail :: mode :- Dashboard.Shows.Slug.Blog.Id.Get.Route,
    -- | @GET /dashboard/shows/:show_slug/blog/new@ - New blog post form
    newGet :: mode :- Dashboard.Shows.Slug.Blog.New.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/blog/new@ - Create new blog post
    newPost :: mode :- Dashboard.Shows.Slug.Blog.New.Post.Route,
    -- | @GET /dashboard/shows/:show_slug/blog/:post_id/edit@ - Edit blog post form
    editGet :: mode :- Dashboard.Shows.Slug.Blog.Id.Edit.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/blog/:post_id/edit@ - Update blog post
    editPost :: mode :- Dashboard.Shows.Slug.Blog.Id.Edit.Post.Route,
    -- | @DELETE /dashboard/shows/:show_slug/blog/:post_id@ - Delete blog post
    delete :: mode :- Dashboard.Shows.Slug.Blog.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard event management routes under @/dashboard/events@.
data DashboardEventsRoutes mode = DashboardEventsRoutes
  { -- | @GET /dashboard/events@ - Event list
    list :: mode :- Dashboard.Events.Get.Route,
    -- | @GET /dashboard/events/new@ - New event form
    newGet :: mode :- Dashboard.Events.New.Get.Route,
    -- | @POST /dashboard/events/new@ - Create event
    newPost :: mode :- Dashboard.Events.New.Post.Route,
    -- | @GET /dashboard/events/:slug@ - Event detail
    detail :: mode :- Dashboard.Events.Slug.Get.Route,
    -- | @GET /dashboard/events/:slug/edit@ - Edit event form
    editGet :: mode :- Dashboard.Events.Slug.Edit.Get.Route,
    -- | @POST /dashboard/events/:slug/edit@ - Update event
    editPost :: mode :- Dashboard.Events.Slug.Edit.Post.Route,
    -- | @DELETE /dashboard/events/:slug@ - Delete event
    delete :: mode :- Dashboard.Events.Slug.Delete.Route,
    -- | @POST /dashboard/events/:id/:slug/feature@ - Toggle frontpage feature
    feature :: mode :- Dashboard.Events.Slug.Feature.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard station blog management routes under @/dashboard/station-blog@.
--
-- For staff and admins to manage official station blog posts.
data DashboardStationBlogRoutes mode = DashboardStationBlogRoutes
  { -- | @GET /dashboard/station-blog@ - Station blog post list
    list :: mode :- Dashboard.StationBlog.Get.Route,
    -- | @GET /dashboard/station-blog/new@ - New station blog post form
    newGet :: mode :- Dashboard.StationBlog.New.Get.Route,
    -- | @POST /dashboard/station-blog/new@ - Create station blog post
    newPost :: mode :- Dashboard.StationBlog.New.Post.Route,
    -- | @GET /dashboard/station-blog/:slug@ - Station blog post detail
    detail :: mode :- Dashboard.StationBlog.Slug.Get.Route,
    -- | @GET /dashboard/station-blog/:slug/edit@ - Edit station blog post form
    editGet :: mode :- Dashboard.StationBlog.Slug.Edit.Get.Route,
    -- | @POST /dashboard/station-blog/:slug/edit@ - Update station blog post
    editPost :: mode :- Dashboard.StationBlog.Slug.Edit.Post.Route,
    -- | @DELETE /dashboard/station-blog/:slug@ - Delete station blog post
    delete :: mode :- Dashboard.StationBlog.Slug.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard show management routes under @/dashboard/shows@.
--
-- It holds the show list, the new show form, and every page of one show. The
-- record only groups the routes. Each Route.hs has its own role gate.
data DashboardShowsRoutes mode = DashboardShowsRoutes
  { -- | @GET /dashboard/shows@ - Show list
    list :: mode :- Dashboard.Shows.Get.Route,
    -- | @GET /dashboard/shows/new@ - New show form
    newGet :: mode :- Dashboard.Shows.New.Get.Route,
    -- | @POST /dashboard/shows/new@ - Create show
    newPost :: mode :- Dashboard.Shows.New.Post.Route,
    -- | @GET /dashboard/shows/:show_slug@ - Show detail
    detail :: mode :- Dashboard.Shows.Slug.Get.Route,
    -- | @GET /dashboard/shows/:show_slug/edit@ - Edit show form
    editGet :: mode :- Dashboard.Shows.Slug.Edit.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/edit@ - Update show
    editPost :: mode :- Dashboard.Shows.Slug.Edit.Post.Route,
    -- | @DELETE /dashboard/shows/:show_slug@ - Delete show (soft delete)
    delete :: mode :- Dashboard.Shows.Slug.Delete.Route,
    -- | @POST /dashboard/shows/:show_slug/restore@ - Restore soft-deleted show
    restorePost :: mode :- Dashboard.Shows.Slug.Restore.Post.Route,
    -- | @/dashboard/shows/:show_slug/episodes/...@ - Episode management routes
    episodes :: mode :- NamedRoutes DashboardShowEpisodesRoutes,
    -- | @/dashboard/shows/:show_slug/blog/...@ - Show blog management routes
    blog :: mode :- NamedRoutes DashboardShowBlogRoutes,
    -- | @/dashboard/shows/:show_slug/promos/...@ - Show promo routes
    promos :: mode :- NamedRoutes DashboardShowPromosRoutes
  }
  deriving stock (Generic)

-- | Dashboard show promo routes under @/dashboard/shows/:show_slug/promos@.
--
-- A host submits and withdraws the promos of their show. Staff review the
-- promos of every show in 'DashboardPromosRoutes'.
data DashboardShowPromosRoutes mode = DashboardShowPromosRoutes
  { -- | @GET /dashboard/shows/:show_slug/promos@ - The show's promos and the submit form
    list :: mode :- Dashboard.Shows.Slug.Promos.Get.Route,
    -- | @POST /dashboard/shows/:show_slug/promos/new@ - Submit a promo for staff review
    newPost :: mode :- Dashboard.Shows.Slug.Promos.New.Post.Route,
    -- | @DELETE /dashboard/shows/:show_slug/promos/:promo_id@ - Withdraw a promo
    delete :: mode :- Dashboard.Shows.Slug.Promos.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard user management routes under @/dashboard/users@.
--
-- Admin-only routes for managing user accounts, roles, and suspensions.
data DashboardUsersRoutes mode = DashboardUsersRoutes
  { -- | @GET /dashboard/users@ - User list with pagination and search
    list :: mode :- Dashboard.Users.Get.Route,
    -- | @GET /dashboard/users/:id@ - User detail
    detail :: mode :- Dashboard.Users.Detail.Get.Route,
    -- | @GET /dashboard/users/:id/edit@ - Edit user form
    editGet :: mode :- Dashboard.Users.Edit.Get.Route,
    -- | @POST /dashboard/users/:id/edit@ - Update user
    editPost :: mode :- Dashboard.Users.Edit.Post.Route,
    -- | @POST /dashboard/users/:id/suspend@ - Suspend user
    suspendPost :: mode :- Dashboard.Users.Suspend.Post.Route,
    -- | @POST /dashboard/users/:id/unsuspend@ - Unsuspend user
    unsuspendPost :: mode :- Dashboard.Users.Unsuspend.Post.Route,
    -- | @POST /dashboard/users/:id/reset-password@ - Assign a new random password
    resetPasswordPost :: mode :- Dashboard.Users.ResetPassword.Post.Route,
    -- | @DELETE /dashboard/users/:id@ - Delete user
    delete :: mode :- Dashboard.Users.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard station ID management routes under @/dashboard/air-breaks/station-ids@.
--
-- Allows hosts to upload, view, play, and download station identification audio clips.
data DashboardStationIdsRoutes mode = DashboardStationIdsRoutes
  { -- | @GET /dashboard/air-breaks/station-ids@ - Station ID list
    list :: mode :- Dashboard.AirBreaks.StationIds.Get.Route,
    -- | @GET /dashboard/air-breaks/station-ids/new@ - New station ID form
    newGet :: mode :- Dashboard.AirBreaks.StationIds.New.Get.Route,
    -- | @POST /dashboard/air-breaks/station-ids/new@ - Create station ID
    newPost :: mode :- Dashboard.AirBreaks.StationIds.New.Post.Route,
    -- | @DELETE /dashboard/air-breaks/station-ids/:id@ - Delete station ID
    delete :: mode :- Dashboard.AirBreaks.StationIds.Id.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard ephemeral upload management routes under @/dashboard/ephemeral-uploads@.
--
-- Allows hosts to upload, view, play, and download ephemeral audio clips for nighttime playback.
data DashboardEphemeralUploadsRoutes mode = DashboardEphemeralUploadsRoutes
  { -- | @GET /dashboard/ephemeral-uploads@ - Ephemeral upload list
    list :: mode :- Dashboard.EphemeralUploads.Get.Route,
    -- | @GET /dashboard/ephemeral-uploads/new@ - New ephemeral upload form
    newGet :: mode :- Dashboard.EphemeralUploads.New.Get.Route,
    -- | @POST /dashboard/ephemeral-uploads/new@ - Create ephemeral upload
    newPost :: mode :- Dashboard.EphemeralUploads.New.Post.Route,
    -- | @GET /dashboard/ephemeral-uploads/:id/edit@ - Edit ephemeral upload form
    editGet :: mode :- Dashboard.EphemeralUploads.Id.Edit.Get.Route,
    -- | @POST /dashboard/ephemeral-uploads/:id/edit@ - Update ephemeral upload
    editPost :: mode :- Dashboard.EphemeralUploads.Id.Edit.Post.Route,
    -- | @DELETE /dashboard/ephemeral-uploads/:id@ - Delete ephemeral upload
    delete :: mode :- Dashboard.EphemeralUploads.Id.Delete.Route,
    -- | @POST /dashboard/ephemeral-uploads/:id/flag@ - Flag ephemeral upload
    flagPost :: mode :- Dashboard.EphemeralUploads.Id.Flag.Post.Route,
    -- | @POST /dashboard/ephemeral-uploads/:id/unflag@ - Unflag ephemeral upload
    unflagPost :: mode :- Dashboard.EphemeralUploads.Id.Unflag.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard site pages management routes under @/dashboard/site-pages@.
--
-- For staff and admins to edit About, Privacy Policy, Terms of Service pages
-- with revision history and rollback functionality.
data DashboardSitePagesRoutes mode = DashboardSitePagesRoutes
  { -- | @GET /dashboard/site-pages@ - Site pages list
    list :: mode :- Dashboard.SitePages.Get.Route,
    -- | @GET /dashboard/site-pages/:slug/edit@ - Edit site page form
    editGet :: mode :- Dashboard.SitePages.Slug.Edit.Get.Route,
    -- | @POST /dashboard/site-pages/:slug/edit@ - Update site page
    editPost :: mode :- Dashboard.SitePages.Slug.Edit.Post.Route,
    -- | @GET /dashboard/site-pages/:slug/history@ - View revision history
    historyGet :: mode :- Dashboard.SitePages.Slug.History.Get.Route,
    -- | @GET /dashboard/site-pages/:slug/revisions/:id@ - View specific revision
    revisionGet :: mode :- Dashboard.SitePages.Slug.Revisions.Id.Get.Route,
    -- | @POST /dashboard/site-pages/:slug/revisions/:id/restore@ - Restore revision
    revisionRestorePost :: mode :- Dashboard.SitePages.Slug.Revisions.Id.Restore.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard stream status and stream control routes under @/dashboard/stream-status@.
--
-- Shows stream status, playback history, and container restart controls.
-- Stream URLs are configured via environment variables (STREAM_URL, METADATA_URL).
data DashboardStreamStatusRoutes mode = DashboardStreamStatusRoutes
  { -- | @GET /dashboard/stream-status@ - Stream status page
    get :: mode :- Dashboard.StreamStatus.Get.Route,
    -- | @POST /dashboard/stream-status/restart/icecast@ - Restart Icecast container
    restartIcecastPost :: mode :- Dashboard.StreamStatus.Restart.Icecast.Post.Route,
    -- | @POST /dashboard/stream-status/restart/liquidsoap@ - Restart Liquidsoap container
    restartLiquidsoapPost :: mode :- Dashboard.StreamStatus.Restart.Liquidsoap.Post.Route,
    -- | @POST /dashboard/stream-status/stop-stream@ - Stop entire stream (Liquidsoap then Icecast)
    stopStreamPost :: mode :- Dashboard.StreamStatus.StopStream.Post.Route,
    -- | @POST /dashboard/stream-status/start-stream@ - Start entire stream (Icecast then Liquidsoap)
    startStreamPost :: mode :- Dashboard.StreamStatus.StartStream.Post.Route
  }
  deriving stock (Generic)

-- | Analytics dashboard routes under @/dashboard/analytics@.
newtype DashboardAnalyticsRoutes mode = DashboardAnalyticsRoutes
  { -- | @GET /dashboard/analytics@ — Analytics overview page
    get :: mode :- Dashboard.Analytics.Get.Route
  }
  deriving stock (Generic)

-- | Dashboard host invitation management routes under @/dashboard/invitations@.
--
-- For staff and admins to create, view, and manage host invitations.
data DashboardInvitationsRoutes mode = DashboardInvitationsRoutes
  { -- | @GET /dashboard/invitations@ - Invitation list
    list :: mode :- Dashboard.Invitations.Get.Route,
    -- | @GET /dashboard/invitations/new@ - New invitation form
    newGet :: mode :- Dashboard.Invitations.New.Get.Route,
    -- | @POST /dashboard/invitations/new@ - Create invitation
    newPost :: mode :- Dashboard.Invitations.New.Post.Route,
    -- | @GET /dashboard/invitations/:invitationId/edit@ - Edit invitation form
    editGet :: mode :- Dashboard.Invitations.Id.Edit.Get.Route,
    -- | @POST /dashboard/invitations/:invitationId/edit@ - Update recipient, schedule, and start date
    editPost :: mode :- Dashboard.Invitations.Id.Edit.Post.Route,
    -- | @POST /dashboard/invitations/:invitationId/resend@ - Re-send invitation email
    resendPost :: mode :- Dashboard.Invitations.Id.Resend.Post.Route,
    -- | @POST /dashboard/invitations/:invitationId/regenerate@ - Regenerate expired invitation
    regenerate :: mode :- Dashboard.Invitations.Regenerate.Route,
    -- | @DELETE /dashboard/invitations/:invitationId@ - Revoke invitation
    delete :: mode :- Dashboard.Invitations.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard newsletter subscriber management routes under @/dashboard/newsletter-subscribers@.
--
-- For staff and admins to view, search, bulk-add, and delete homepage
-- newsletter signups.
data DashboardNewsletterSubscribersRoutes mode = DashboardNewsletterSubscribersRoutes
  { -- | @GET /dashboard/newsletter-subscribers@ - Subscriber list with search + pagination
    list :: mode :- Dashboard.NewsletterSubscribers.Get.Route,
    -- | @GET /dashboard/newsletter-subscribers/bulk@ - Bulk add form
    bulkGet :: mode :- Dashboard.NewsletterSubscribers.Bulk.Get.Route,
    -- | @POST /dashboard/newsletter-subscribers/bulk@ - Submit bulk add
    bulkPost :: mode :- Dashboard.NewsletterSubscribers.Bulk.Post.Route,
    -- | @DELETE /dashboard/newsletter-subscribers/:subscriberId@ - Delete subscriber
    delete :: mode :- Dashboard.NewsletterSubscribers.Delete.Route
  }
  deriving stock (Generic)

-- | Dashboard store management routes under @/dashboard/store@.
--
-- For staff and admins to manage the online store: products, orders, and settings.
data DashboardStoreRoutes mode = DashboardStoreRoutes
  { -- | @/dashboard/store/products/...@ - Product management routes
    products :: mode :- NamedRoutes DashboardStoreProductsRoutes,
    -- | @/dashboard/store/orders/...@ - Order management routes
    orders :: mode :- NamedRoutes DashboardStoreOrdersRoutes,
    -- | @/dashboard/store/settings/...@ - Store settings routes
    settings :: mode :- NamedRoutes DashboardStoreSettingsRoutes
  }
  deriving stock (Generic)

-- | Dashboard store product management routes under @/dashboard/store/products@.
data DashboardStoreProductsRoutes mode = DashboardStoreProductsRoutes
  { -- | @GET /dashboard/store/products@ - Product list
    list :: mode :- Dashboard.Store.Products.Get.Route,
    -- | @POST /dashboard/store/products/create@ - Inline create product
    inlineCreate :: mode :- Dashboard.Store.Products.Create.Post.Route,
    -- | @GET /dashboard/store/products/:id@ - Product detail
    detail :: mode :- Dashboard.Store.Products.Id.Get.Route,
    -- | @GET /dashboard/store/products/:id/edit@ - Edit product form
    editGet :: mode :- Dashboard.Store.Products.Id.Edit.Get.Route,
    -- | @POST /dashboard/store/products/:id/edit@ - Update product
    editPost :: mode :- Dashboard.Store.Products.Id.Edit.Post.Route,
    -- | @POST /dashboard/store/products/:id/deactivate@ - Deactivate product
    deactivate :: mode :- Dashboard.Store.Products.Id.Deactivate.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard store settings routes under @/dashboard/store/settings@.
data DashboardStoreSettingsRoutes mode = DashboardStoreSettingsRoutes
  { -- | @GET /dashboard/store/settings@ - Store settings page
    get :: mode :- Dashboard.Store.Settings.Get.Route,
    -- | @POST /dashboard/store/settings@ - Update store settings
    post :: mode :- Dashboard.Store.Settings.Post.Route
  }
  deriving stock (Generic)

-- | Dashboard store orders routes under @/dashboard/store/orders@.
data DashboardStoreOrdersRoutes mode = DashboardStoreOrdersRoutes
  { -- | @GET /dashboard/store/orders@ - Order list
    list :: mode :- Dashboard.Store.Orders.Get.Route,
    -- | @GET /dashboard/store/orders/:id@ - Order detail
    detail :: mode :- Dashboard.Store.Orders.Id.Get.Route,
    -- | @POST /dashboard/store/orders/:id/status@ - Update order status
    status :: mode :- Dashboard.Store.Orders.Id.Status.Post.Route,
    -- | @POST /dashboard/store/orders/:id/notes@ - Update order notes
    notes :: mode :- Dashboard.Store.Orders.Id.Notes.Post.Route,
    -- | @POST /dashboard/store/orders/:id/label@ - Purchase shipping label
    purchaseLabel :: mode :- Dashboard.Store.Orders.Id.Label.Post.Route
  }
  deriving stock (Generic)

-- | Staged file upload API routes under @/api/uploads@.
--
-- These endpoints support YouTube/Bandcamp-style background uploads where
-- files are uploaded immediately on selection, and a token is returned
-- to be submitted with the form.
--
-- Currently only audio uploads use staged uploads since they are large files
-- that benefit from background uploading. Image uploads use direct form submission.
data UploadRoutes mode = UploadRoutes
  { -- | @POST /api/uploads/audio@ - Upload audio file and get token
    audioPost :: mode :- Uploads.Audio.Post.Route,
    -- | @OPTIONS /api/uploads/audio@ - CORS preflight for cross-origin uploads
    audioOptions :: mode :- Uploads.Audio.Post.OptionsRoute
  }
  deriving stock (Generic)

-- | Playout API routes under @/api/playout@.
--
-- These endpoints are used by Liquidsoap to fetch audio URLs for playback.
-- They are public (no authentication required) and return JSON.
data PlayoutRoutes mode = PlayoutRoutes
  { -- | @GET /api/playout/now@ - Get currently airing episode audio URL
    now :: mode :- Playout.Now.Get.Route,
    -- | @POST /api/playout/played@ - Log a track that started playing
    played :: mode :- Playout.Played.Post.Route
  }
  deriving stock (Generic)

-- | Analytics API routes under @/api/analytics@.
--
-- Internal analytics endpoints for tracking user engagement.
-- Public (no authentication required).
newtype AnalyticsRoutes mode = AnalyticsRoutes
  { -- | @POST /api/analytics/episode-play@ - Record an archived episode play
    episodePlay :: mode :- Analytics.EpisodePlay.Post.Route
  }
  deriving stock (Generic)

-- | Public storefront routes under @/store@.
--
-- Customer-facing pages for browsing products and managing cart.
data StoreRoutes mode = StoreRoutes
  { -- | @GET /store@ - Product listing page
    list :: mode :- Store.List.Get.Route,
    -- | @GET /store/products/:slug@ - Product detail page
    product :: mode :- Store.Products.Slug.Get.Route,
    -- | @GET /store/cart@ - Cart page
    cart :: mode :- Store.Cart.Get.Route,
    -- | @GET /store/checkout@ - Checkout page
    checkout :: mode :- Store.Checkout.Get.Route,
    -- | @GET /store/orders/:order-number/confirmation@ - Order confirmation page
    orderConfirmation :: mode :- Store.Orders.Confirmation.Get.Route
  }
  deriving stock (Generic)

-- | Store API routes under @/api/store@.
--
-- Backend endpoints for store operations (cart validation, checkout, shipping).
data StoreApiRoutes mode = StoreApiRoutes
  { -- | @POST /api/store/cart/validate@ - Validate cart contents
    cartValidate :: mode :- Store.Cart.Validate.Post.Route,
    -- | @POST /api/store/shipping-rates@ - Get shipping rates for address
    shippingRates :: mode :- Store.ShippingRates.Post.Route,
    -- | @POST /api/store/checkout/create-session@ - Create Stripe checkout session
    createSession :: mode :- Store.Checkout.CreateSession.Post.Route
  }
  deriving stock (Generic)

-- | Webhook routes under @/api/webhooks@.
--
-- Endpoints for external service callbacks (Stripe, Mailchimp, etc.).
data WebhookRoutes mode = WebhookRoutes
  { -- | @POST /api/webhooks/stripe@ - Stripe webhook handler
    stripe :: mode :- Webhooks.Stripe.Post.Route,
    -- | @GET /api/webhooks/mailchimp@ - Mailchimp URL validation probe
    mailchimpGet :: mode :- Webhooks.Mailchimp.Get.Route,
    -- | @POST /api/webhooks/mailchimp@ - Mailchimp event delivery
    mailchimpPost :: mode :- Webhooks.Mailchimp.Post.Route
  }
  deriving stock (Generic)
