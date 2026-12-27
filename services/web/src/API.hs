{-# LANGUAGE DuplicateRecordFields #-}

module API
  ( -- * Server
    runApi,
    server,

    -- * Re-exports from API.Types
    API,
    Routes (..),
    BlogRoutes (..),
    EventsRoutes (..),
    ShowsRoutes (..),
    ShowBlogRoutes (..),
    ShowEpisodesRoutes (..),
    UserRoutes (..),
    DashboardRoutes (..),
    DashboardAdminRoutes (..),
    DashboardAirBreaksRoutes (..),
    DashboardInvitationsRoutes (..),
    DashboardNotificationsRoutes (..),
    DashboardEventsRoutes (..),
    DashboardStationBlogRoutes (..),
    DashboardStationIdsRoutes (..),
    DashboardEphemeralUploadsRoutes (..),
    DashboardShowsRoutes (..),
    DashboardShowEpisodesRoutes (..),
    DashboardShowBlogRoutes (..),
    DashboardShowPromosRoutes (..),
    DashboardUsersRoutes (..),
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
    InviteRoutes (..),
    UploadRoutes (..),
    PlayoutRoutes (..),
    AnalyticsRoutes (..),

    -- * Re-exports from API.Links (for backward compatibility)
    module API.Links,
  )
where

--------------------------------------------------------------------------------

import API.About.Get.Handler qualified as About.Get
import API.Analytics.EpisodePlay.Post.Handler qualified as Analytics.EpisodePlay.Post
import API.Archive.Get.Handler qualified as Archive.Get
import API.Blog.Get.Handler qualified as Blog.Get
import API.Blog.Post.Get.Handler qualified as Blog.Post.Get
import API.Dashboard.AirBreaks.BreakItems.Shared qualified as BreakItems.Shared
import API.Dashboard.AirBreaks.Plan.Get.Handler qualified as Dashboard.AirBreaks.Plan.Get
import API.Dashboard.AirBreaks.Promos.Get.Handler qualified as Dashboard.AirBreaks.Promos.Get
import API.Dashboard.AirBreaks.Promos.Id.Approve.Post.Handler qualified as Dashboard.AirBreaks.Promos.Id.Approve.Post
import API.Dashboard.AirBreaks.Promos.Id.Delete.Handler qualified as Dashboard.AirBreaks.Promos.Id.Delete
import API.Dashboard.AirBreaks.Promos.Id.Reject.Post.Handler qualified as Dashboard.AirBreaks.Promos.Id.Reject.Post
import API.Dashboard.AirBreaks.StationIds.Get.Handler qualified as Dashboard.AirBreaks.StationIds.Get
import API.Dashboard.AirBreaks.StationIds.Id.Delete.Handler qualified as Dashboard.AirBreaks.StationIds.Id.Delete
import API.Dashboard.AirBreaks.StationIds.New.Get.Handler qualified as Dashboard.AirBreaks.StationIds.New.Get
import API.Dashboard.AirBreaks.StationIds.New.Post.Handler qualified as Dashboard.AirBreaks.StationIds.New.Post
import API.Dashboard.AirBreaks.Timeline.Get.Handler qualified as Dashboard.AirBreaks.Timeline.Get
import API.Dashboard.AirBreaks.Underwriters.Get.Handler qualified as Dashboard.AirBreaks.Underwriters.Get
import API.Dashboard.AirBreaks.Underwriters.Id.Edit.Post.Handler qualified as Dashboard.AirBreaks.Underwriters.Id.Edit.Post
import API.Dashboard.AirBreaks.Underwriters.New.Post.Handler qualified as Dashboard.AirBreaks.Underwriters.New.Post
import API.Dashboard.AirBreaks.Underwriting.Delivery.Get.Handler qualified as Dashboard.AirBreaks.Underwriting.Delivery.Get
import API.Dashboard.Analytics.Get.Handler qualified as Dashboard.Analytics.Get
import API.Dashboard.CurrentShow.Get.Handler qualified as Dashboard.CurrentShow.Get
import API.Dashboard.EmailSends.Get.Handler qualified as Dashboard.EmailSends.Get
import API.Dashboard.EphemeralUploads.Get.Handler qualified as Dashboard.EphemeralUploads.Get
import API.Dashboard.EphemeralUploads.Id.Delete.Handler qualified as Dashboard.EphemeralUploads.Id.Delete
import API.Dashboard.EphemeralUploads.Id.Edit.Get.Handler qualified as Dashboard.EphemeralUploads.Id.Edit.Get
import API.Dashboard.EphemeralUploads.Id.Edit.Post.Handler qualified as Dashboard.EphemeralUploads.Id.Edit.Post
import API.Dashboard.EphemeralUploads.Id.Flag.Post.Handler qualified as Dashboard.EphemeralUploads.Id.Flag.Post
import API.Dashboard.EphemeralUploads.Id.Unflag.Post.Handler qualified as Dashboard.EphemeralUploads.Id.Unflag.Post
import API.Dashboard.EphemeralUploads.New.Get.Handler qualified as Dashboard.EphemeralUploads.New.Get
import API.Dashboard.EphemeralUploads.New.Post.Handler qualified as Dashboard.EphemeralUploads.New.Post
import API.Dashboard.Episodes.Redirect.Handler qualified as Dashboard.Episodes.Redirect
import API.Dashboard.Events.Get.Handler qualified as Dashboard.Events.Get
import API.Dashboard.Events.New.Get.Handler qualified as Dashboard.Events.New.Get
import API.Dashboard.Events.New.Post.Handler qualified as Dashboard.Events.New.Post
import API.Dashboard.Events.Slug.Delete.Handler qualified as Dashboard.Events.Slug.Delete
import API.Dashboard.Events.Slug.Edit.Get.Handler qualified as Dashboard.Events.Slug.Edit.Get
import API.Dashboard.Events.Slug.Edit.Post.Handler qualified as Dashboard.Events.Slug.Edit.Post
import API.Dashboard.Events.Slug.Feature.Post.Handler qualified as Dashboard.Events.Slug.Feature.Post
import API.Dashboard.Events.Slug.Get.Handler qualified as Dashboard.Events.Slug.Get
import API.Dashboard.Get.Handler qualified as Dashboard.Get
import API.Dashboard.Invitations.Delete.Handler qualified as Dashboard.Invitations.Delete
import API.Dashboard.Invitations.Get.Handler qualified as Dashboard.Invitations.Get
import API.Dashboard.Invitations.Id.Edit.Get.Handler qualified as Dashboard.Invitations.Id.Edit.Get
import API.Dashboard.Invitations.Id.Edit.Post.Handler qualified as Dashboard.Invitations.Id.Edit.Post
import API.Dashboard.Invitations.Id.Resend.Post.Handler qualified as Dashboard.Invitations.Id.Resend.Post
import API.Dashboard.Invitations.New.Get.Handler qualified as Dashboard.Invitations.New.Get
import API.Dashboard.Invitations.New.Post.Handler qualified as Dashboard.Invitations.New.Post
import API.Dashboard.Invitations.Regenerate.Handler qualified as Dashboard.Invitations.Regenerate
import API.Dashboard.MissingEpisodes.Get.Handler qualified as Dashboard.MissingEpisodes.Get
import API.Dashboard.NewsletterSubscribers.Bulk.Get.Handler qualified as Dashboard.NewsletterSubscribers.Bulk.Get
import API.Dashboard.NewsletterSubscribers.Bulk.Post.Handler qualified as Dashboard.NewsletterSubscribers.Bulk.Post
import API.Dashboard.NewsletterSubscribers.Delete.Handler qualified as Dashboard.NewsletterSubscribers.Delete
import API.Dashboard.NewsletterSubscribers.Get.Handler qualified as Dashboard.NewsletterSubscribers.Get
import API.Dashboard.Notifications.Get.Handler qualified as Dashboard.Notifications.Get
import API.Dashboard.Notifications.Id.Close.Post.Handler qualified as Dashboard.Notifications.Id.Close.Post
import API.Dashboard.Notifications.Id.Get.Handler qualified as Dashboard.Notifications.Id.Get
import API.Dashboard.Notifications.Id.Read.Post.Handler qualified as Dashboard.Notifications.Id.Read.Post
import API.Dashboard.Notifications.New.Get.Handler qualified as Dashboard.Notifications.New.Get
import API.Dashboard.Notifications.New.Post.Handler qualified as Dashboard.Notifications.New.Post
import API.Dashboard.Notifications.ReadAll.Post.Handler qualified as Dashboard.Notifications.ReadAll.Post
import API.Dashboard.Notifications.Status.Get.Handler qualified as Dashboard.Notifications.Status.Get
import API.Dashboard.Profile.Edit.Get.Handler qualified as Dashboard.Profile.Edit.Get
import API.Dashboard.Profile.Edit.Post.Handler qualified as Dashboard.Profile.Edit.Post
import API.Dashboard.Shows.Get.Handler qualified as Dashboard.Shows.Get
import API.Dashboard.Shows.New.Get.Handler qualified as Dashboard.Shows.New.Get
import API.Dashboard.Shows.New.Post.Handler qualified as Dashboard.Shows.New.Post
import API.Dashboard.Shows.Slug.Blog.Get.Handler qualified as Dashboard.Shows.Slug.Blog.Get
import API.Dashboard.Shows.Slug.Blog.Id.Delete.Handler qualified as Dashboard.Shows.Slug.Blog.Id.Delete
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Handler qualified as Dashboard.Shows.Slug.Blog.Id.Edit.Get
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Handler qualified as Dashboard.Shows.Slug.Blog.Id.Edit.Post
import API.Dashboard.Shows.Slug.Blog.Id.Get.Handler qualified as Dashboard.Shows.Slug.Blog.Id.Get
import API.Dashboard.Shows.Slug.Blog.New.Get.Handler qualified as Dashboard.Shows.Slug.Blog.New.Get
import API.Dashboard.Shows.Slug.Blog.New.Post.Handler qualified as Dashboard.Shows.Slug.Blog.New.Post
import API.Dashboard.Shows.Slug.Delete.Handler qualified as Dashboard.Shows.Slug.Delete
import API.Dashboard.Shows.Slug.Edit.Get.Handler qualified as Dashboard.Shows.Slug.Edit.Get
import API.Dashboard.Shows.Slug.Edit.Post.Handler qualified as Dashboard.Shows.Slug.Edit.Post
import API.Dashboard.Shows.Slug.Episodes.Get.Handler qualified as Dashboard.Shows.Slug.Episodes.Get
import API.Dashboard.Shows.Slug.Episodes.New.Get.Handler qualified as Dashboard.Shows.Slug.Episodes.New.Get
import API.Dashboard.Shows.Slug.Episodes.New.Post.Handler qualified as Dashboard.Shows.Slug.Episodes.New.Post
import API.Dashboard.Shows.Slug.Episodes.Number.Delete.Handler qualified as Dashboard.Shows.Slug.Episodes.Number.Delete
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Handler qualified as Dashboard.Shows.Slug.Episodes.Number.Edit.Get
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Post.Handler qualified as Dashboard.Shows.Slug.Episodes.Number.Edit.Post
import API.Dashboard.Shows.Slug.Episodes.Number.Get.Handler qualified as Dashboard.Shows.Slug.Episodes.Number.Get
import API.Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post.Handler qualified as Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post
import API.Dashboard.Shows.Slug.Get.Handler qualified as Dashboard.Shows.Slug.Get
import API.Dashboard.Shows.Slug.Promos.Get.Handler qualified as Dashboard.Shows.Slug.Promos.Get
import API.Dashboard.Shows.Slug.Promos.Id.Delete.Handler qualified as Dashboard.Shows.Slug.Promos.Id.Delete
import API.Dashboard.Shows.Slug.Promos.New.Post.Handler qualified as Dashboard.Shows.Slug.Promos.New.Post
import API.Dashboard.Shows.Slug.Restore.Post.Handler qualified as Dashboard.Shows.Slug.Restore.Post
import API.Dashboard.SitePages.Get.Handler qualified as Dashboard.SitePages.Get
import API.Dashboard.SitePages.Slug.Edit.Get.Handler qualified as Dashboard.SitePages.Slug.Edit.Get
import API.Dashboard.SitePages.Slug.Edit.Post.Handler qualified as Dashboard.SitePages.Slug.Edit.Post
import API.Dashboard.SitePages.Slug.History.Get.Handler qualified as Dashboard.SitePages.Slug.History.Get
import API.Dashboard.SitePages.Slug.Revisions.Id.Get.Handler qualified as Dashboard.SitePages.Slug.Revisions.Id.Get
import API.Dashboard.SitePages.Slug.Revisions.Id.Restore.Post.Handler qualified as Dashboard.SitePages.Slug.Revisions.Id.Restore.Post
import API.Dashboard.StationBlog.Get.Handler qualified as Dashboard.StationBlog.Get
import API.Dashboard.StationBlog.New.Get.Handler qualified as Dashboard.StationBlog.New.Get
import API.Dashboard.StationBlog.New.Post.Handler qualified as Dashboard.StationBlog.New.Post
import API.Dashboard.StationBlog.Slug.Delete.Handler qualified as Dashboard.StationBlog.Slug.Delete
import API.Dashboard.StationBlog.Slug.Edit.Get.Handler qualified as Dashboard.StationBlog.Slug.Edit.Get
import API.Dashboard.StationBlog.Slug.Edit.Post.Handler qualified as Dashboard.StationBlog.Slug.Edit.Post
import API.Dashboard.StationBlog.Slug.Get.Handler qualified as Dashboard.StationBlog.Slug.Get
import API.Dashboard.Store.Orders.Get.Handler qualified as Dashboard.Store.Orders.Get
import API.Dashboard.Store.Orders.Id.Get.Handler qualified as Dashboard.Store.Orders.Id.Get
import API.Dashboard.Store.Orders.Id.Label.Post.Handler qualified as Dashboard.Store.Orders.Id.Label.Post
import API.Dashboard.Store.Orders.Id.Notes.Post.Handler qualified as Dashboard.Store.Orders.Id.Notes.Post
import API.Dashboard.Store.Orders.Id.Status.Post.Handler qualified as Dashboard.Store.Orders.Id.Status.Post
import API.Dashboard.Store.Products.Create.Post.Handler qualified as Dashboard.Store.Products.Create.Post
import API.Dashboard.Store.Products.Get.Handler qualified as Dashboard.Store.Products.Get
import API.Dashboard.Store.Products.Id.Deactivate.Post.Handler qualified as Dashboard.Store.Products.Id.Deactivate.Post
import API.Dashboard.Store.Products.Id.Edit.Get.Handler qualified as Dashboard.Store.Products.Id.Edit.Get
import API.Dashboard.Store.Products.Id.Edit.Post.Handler qualified as Dashboard.Store.Products.Id.Edit.Post
import API.Dashboard.Store.Products.Id.Get.Handler qualified as Dashboard.Store.Products.Id.Get
import API.Dashboard.Store.Settings.Get.Handler qualified as Dashboard.Store.Settings.Get
import API.Dashboard.Store.Settings.Post.Handler qualified as Dashboard.Store.Settings.Post
import API.Dashboard.StreamStatus.Get.Handler qualified as Dashboard.StreamStatus.Get
import API.Dashboard.StreamStatus.Restart.Icecast.Post.Handler qualified as Dashboard.StreamStatus.Restart.Icecast.Post
import API.Dashboard.StreamStatus.Restart.Liquidsoap.Post.Handler qualified as Dashboard.StreamStatus.Restart.Liquidsoap.Post
import API.Dashboard.StreamStatus.StartStream.Post.Handler qualified as Dashboard.StreamStatus.StartStream.Post
import API.Dashboard.StreamStatus.StopStream.Post.Handler qualified as Dashboard.StreamStatus.StopStream.Post
import API.Dashboard.Users.Delete.Handler qualified as Dashboard.Users.Delete
import API.Dashboard.Users.Detail.Get.Handler qualified as Dashboard.Users.Detail.Get
import API.Dashboard.Users.Edit.Get.Handler qualified as Dashboard.Users.Edit.Get
import API.Dashboard.Users.Edit.Post.Handler qualified as Dashboard.Users.Edit.Post
import API.Dashboard.Users.Get.Handler qualified as Dashboard.Users.Get
import API.Dashboard.Users.ResetPassword.Post.Handler qualified as Dashboard.Users.ResetPassword.Post
import API.Dashboard.Users.Suspend.Post.Handler qualified as Dashboard.Users.Suspend.Post
import API.Dashboard.Users.Unsuspend.Post.Handler qualified as Dashboard.Users.Unsuspend.Post
import API.Debug.Version.Get.Handler qualified as Debug.Version.Get
import API.Donate.Get.Handler qualified as Donate.Get
import API.Events.Event.Get.Handler qualified as Events.Event.Get
import API.Events.Get.Handler qualified as Events.Get
import API.Feed.Get.Handler qualified as Feed.Get
import API.Get.Handler qualified as Root.Get
import API.Invite.Token.Get.Handler qualified as Invite.Token.Get
import API.Invite.Token.Post.Handler qualified as Invite.Token.Post
import API.Links
import API.Media.Get.Handler qualified as Media.Get
import API.Newsletter.Subscribe.Post.Handler qualified as Newsletter.Subscribe.Post
import API.Playout.Now.Get.Handler qualified as Playout.Now.Get
import API.Playout.Played.Post.Handler qualified as Playout.Played.Post
import API.PrivacyPolicy.Get.Handler qualified as PrivacyPolicy.Get
import API.Schedule.Get.Handler qualified as Schedule.Get
import API.Shows.Get.Handler qualified as Shows.Get
import API.Shows.Slug.Blog.Get.Handler qualified as Show.Blog.Get
import API.Shows.Slug.Blog.Post.Get.Handler qualified as Show.Blog.Post.Get
import API.Shows.Slug.Episode.Get.Handler qualified as Episodes.Get
import API.Shows.Slug.Feed.Get.Handler qualified as Show.Feed.Get
import API.Shows.Slug.Get.Handler qualified as Show.Get
import API.Static.Get.Handler qualified as Static.Get
import API.Store.Cart.Get.Handler qualified as Store.Cart.Get
import API.Store.Cart.Validate.Post.Handler qualified as Store.Cart.Validate.Post
import API.Store.Checkout.CreateSession.Post.Handler qualified as Store.Checkout.CreateSession.Post
import API.Store.Checkout.Get.Handler qualified as Store.Checkout.Get
import API.Store.List.Get.Handler qualified as Store.List.Get
import API.Store.Orders.Confirmation.Get.Handler qualified as Store.Orders.Confirmation.Get
import API.Store.Products.Slug.Get.Handler qualified as Store.Products.Slug.Get
import API.Store.ShippingRates.Post.Handler qualified as Store.ShippingRates.Post
import API.Stream.NowPlaying.Get.Handler qualified as Stream.NowPlaying.Get
import API.TermsOfService.Get.Handler qualified as TermsOfService.Get
import API.Types
import API.Uploads.Audio.Post.Handler qualified as Uploads.Audio.Post
import API.User.ForgotPassword.Get.Handler qualified as User.ForgotPassword.Get
import API.User.ForgotPassword.Post.Handler qualified as User.ForgotPassword.Post
import API.User.Login.Get.Handler qualified as User.Login.Get
import API.User.Login.Post.Handler qualified as User.Login.Post
import API.User.Logout.Get.Handler qualified as User.Logout.Get
import API.User.Logout.Post.Handler qualified as User.Logout.Post
import API.User.Register.Get.Handler qualified as User.Register.Get
import API.User.Register.Post.Handler qualified as User.Register.Post
import API.User.ResetPassword.Get.Handler qualified as User.ResetPassword.Get
import API.User.ResetPassword.Post.Handler qualified as User.ResetPassword.Post
import API.User.VerifyEmail.Get.Handler qualified as User.VerifyEmail.Get
import API.User.VerifyEmailResend.Post.Handler qualified as User.VerifyEmailResend.Post
import API.User.VerifyEmailSent.Get.Handler qualified as User.VerifyEmailSent.Get
import API.Webhooks.Mailchimp.Get.Handler qualified as Webhooks.Mailchimp.Get
import API.Webhooks.Mailchimp.Post.Handler qualified as Webhooks.Mailchimp.Post
import API.Webhooks.Stripe.Post.Handler qualified as Webhooks.Stripe.Post
import App qualified
import App.Auth.ResourceGate (ResourceHandler)
import App.Auth.Roles (RoleAuth, SomeRole, roleAuthHandler, roleRejectionHandler, showResourceHandler)
import App.Auth.ShowGate (AuthorizedShow)
import App.Context (AppContext (..))
import App.CustomContext (buildCustomContext, loadCustomConfigs)
import App.ErrorFormatters (errorFormatters)
import App.Monad (AppM)
import App.RequestLog (requestLogger)
import Component.NotFound (notFoundPage)
import Data.Function ((&))
import Data.Has (getter)
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Middleware.Flash (flashMiddleware)
import Middleware.NotFound (notFoundMiddleware)
import Middleware.RateLimit (rateLimitMiddleware)
import Middleware.SecurityHeaders (securityHeadersMiddleware)
import Middleware.ValidateEncoding (validateEncodingMiddleware)
import Network.Wai (Request)
import Network.Wai.Handler.Warp qualified as Warp
import Servant (Context ((:.)))
import Servant qualified
import Servant.Auth.Roles (RejectionHandler)
import Servant.Server.Experimental.Auth (AuthHandler)

--------------------------------------------------------------------------------

-- | The entries of the Servant context, in order.
type ServantContext =
  '[ AuthHandler Request (SomeRole RoleAuth),
     RejectionHandler UserMetadata.UserRole RoleAuth,
     ResourceHandler UserMetadata.UserRole RoleAuth Slug AuthorizedShow,
     Servant.ErrorFormatters
   ]

-- | Run the API server with the custom context.
--
-- Uses two-phase initialization:
-- 1. Load configs (pure env var reading) before withAppResources
-- 2. Build resources with AppContext inside withAppResources callback
--
-- Wraps the Servant application with 404 middleware that replaces
-- plain-text routing misses with a styled HTML page.
runApi :: IO ()
runApi = do
  configs <- loadCustomConfigs

  App.withAppResources () $ \baseAppCtx ->
    buildCustomContext baseAppCtx configs $ \customCtx -> do
      rateLimiter <- rateLimitMiddleware

      let appCtx = baseAppCtx {appCustom = customCtx}

          -- Render the 404 page (no user context). The page with no flash
          -- renders once, at startup.
          renderNotFound = Lucid.renderBS . notFoundPage (getter customCtx) (getter customCtx)
          notFoundPlain = renderNotFound Nothing
          notFoundHtml = maybe notFoundPlain (renderNotFound . Just)

          -- Replace the request logger of web-server-core. It writes secrets.
          warpSettings =
            App.mkWarpSettings (appLoggerEnv appCtx) (appWarpConfig appCtx)
              & Warp.setLogger (requestLogger (appLoggerEnv appCtx))
          -- Build the WAI application with 404 middleware. The Servant
          -- context holds the auth handler and the rejection handler of the
          -- role gates, the check of the show gate, and the error formatters.
          servantCtx =
            roleAuthHandler (appLoggerEnv appCtx) (appDbPool appCtx) (appEnvironment appCtx)
              :. roleRejectionHandler (appLoggerEnv appCtx)
              :. showResourceHandler (appLoggerEnv appCtx) (appDbPool appCtx)
              :. errorFormatters
              :. Servant.EmptyContext
          app =
            validateEncodingMiddleware
              . securityHeadersMiddleware
              . flashMiddleware
              . rateLimiter
              . notFoundMiddleware notFoundHtml
              $ App.mkAppWithContext @API @ServantContext servantCtx (const server) appCtx

      Warp.runSettings warpSettings app

--------------------------------------------------------------------------------

server :: Servant.ServerT API AppM
server =
  Routes
    { rootGet = Root.Get.handler,
      staticGet = Static.Get.handler,
      mediaGet = Media.Get.handler,
      aboutGet = About.Get.handler,
      archiveGet = Archive.Get.handler,
      feedGet = Feed.Get.handler,
      donateGet = Donate.Get.handler,
      privacyPolicyGet = PrivacyPolicy.Get.handler,
      termsOfServiceGet = TermsOfService.Get.handler,
      blog = blogRoutes,
      events = eventsRoutes,
      schedule = Schedule.Get.handler,
      shows = showsRoutes,
      user = userRoutes,
      invite = inviteRoutes,
      dashboard = dashboardRoutes,
      uploads = uploadRoutes,
      playout = playoutRoutes,
      analytics = analyticsRoutes,
      store = storeRoutes,
      storeApi = storeApiRoutes,
      webhooks = webhookRoutes,
      streamNowPlaying = Stream.NowPlaying.Get.handler,
      newsletterSubscribePost = Newsletter.Subscribe.Post.handler,
      debugVersion = Debug.Version.Get.handler
    }
  where
    blogRoutes =
      BlogRoutes
        { list = Blog.Get.handler,
          postWithSlug = Blog.Post.Get.handlerWithSlug,
          postWithoutSlug = Blog.Post.Get.handlerWithoutSlug
        }

    eventsRoutes =
      EventsRoutes
        { list = Events.Get.handler,
          detailWithSlug = Events.Event.Get.handlerWithSlug,
          detailWithoutSlug = Events.Event.Get.handlerWithoutSlug
        }

    showsRoutes =
      ShowsRoutes
        { list = Shows.Get.handler,
          detail = Show.Get.handler,
          feed = Show.Feed.Get.handler,
          blog = showBlogRoutes,
          episodes = showEpisodesRoutes
        }

    showBlogRoutes =
      ShowBlogRoutes
        { list = Show.Blog.Get.handler,
          postWithSlug = Show.Blog.Post.Get.handlerWithSlug,
          postWithoutSlug = Show.Blog.Post.Get.handlerWithoutSlug
        }

    showEpisodesRoutes =
      ShowEpisodesRoutes
        { detail = Episodes.Get.handler
        }

    userRoutes =
      UserRoutes
        { loginGet = User.Login.Get.handler,
          loginPost = User.Login.Post.handler,
          logoutGet = User.Logout.Get.handler,
          logoutPost = User.Logout.Post.handler,
          registerGet = User.Register.Get.handler,
          registerPost = User.Register.Post.handler,
          verifyEmailGet = User.VerifyEmail.Get.handler,
          verifyEmailSentGet = User.VerifyEmailSent.Get.handler,
          verifyEmailResendPost = User.VerifyEmailResend.Post.handler,
          forgotPasswordGet = User.ForgotPassword.Get.handler,
          forgotPasswordPost = User.ForgotPassword.Post.handler,
          resetPasswordGet = User.ResetPassword.Get.handler,
          resetPasswordPost = User.ResetPassword.Post.handler
        }

    inviteRoutes =
      InviteRoutes
        { onboardGet = Invite.Token.Get.handler,
          onboardPost = Invite.Token.Post.handler
        }

    dashboardRoutes =
      DashboardRoutes
        { home = Dashboard.Get.handler,
          episodesRedirect = Dashboard.Episodes.Redirect.handler,
          currentShow = Dashboard.CurrentShow.Get.handler,
          profileEditGet = Dashboard.Profile.Edit.Get.handler,
          profileEditPost = Dashboard.Profile.Edit.Post.handler,
          shows = dashboardShowsRoutes,
          ephemeralUploads = dashboardEphemeralUploadsRoutes,
          admin = dashboardAdminRoutes,
          airBreaks = dashboardAirBreaksRoutes,
          notifications = dashboardNotificationsRoutes
        }

    dashboardNotificationsRoutes =
      DashboardNotificationsRoutes
        { list = Dashboard.Notifications.Get.handler,
          status = Dashboard.Notifications.Status.Get.handler,
          newGet = Dashboard.Notifications.New.Get.handler,
          newPost = Dashboard.Notifications.New.Post.handler,
          open = Dashboard.Notifications.Id.Get.handler,
          close = Dashboard.Notifications.Id.Close.Post.handler,
          markRead = Dashboard.Notifications.Id.Read.Post.handler,
          readAll = Dashboard.Notifications.ReadAll.Post.handler
        }

    dashboardStationIdsRoutes =
      DashboardStationIdsRoutes
        { list = Dashboard.AirBreaks.StationIds.Get.handler,
          newGet = Dashboard.AirBreaks.StationIds.New.Get.handler,
          newPost = Dashboard.AirBreaks.StationIds.New.Post.handler,
          delete = Dashboard.AirBreaks.StationIds.Id.Delete.handler
        }

    dashboardEphemeralUploadsRoutes =
      DashboardEphemeralUploadsRoutes
        { list = Dashboard.EphemeralUploads.Get.handler,
          newGet = Dashboard.EphemeralUploads.New.Get.handler,
          newPost = Dashboard.EphemeralUploads.New.Post.handler,
          editGet = Dashboard.EphemeralUploads.Id.Edit.Get.handler,
          editPost = Dashboard.EphemeralUploads.Id.Edit.Post.handler,
          delete = Dashboard.EphemeralUploads.Id.Delete.handler,
          flagPost = Dashboard.EphemeralUploads.Id.Flag.Post.handler,
          unflagPost = Dashboard.EphemeralUploads.Id.Unflag.Post.handler
        }

    dashboardAdminRoutes =
      DashboardAdminRoutes
        { invitations = dashboardInvitationsRoutes,
          stationBlog = dashboardStationBlogRoutes,
          events = dashboardEventsRoutes,
          users = dashboardUsersRoutes,
          sitePages = dashboardSitePagesRoutes,
          streamStatus = dashboardStreamStatusRoutes,
          missingEpisodes = Dashboard.MissingEpisodes.Get.handler,
          emailSends = Dashboard.EmailSends.Get.handler,
          analytics = dashboardAnalyticsRoutes,
          store = dashboardStoreRoutes,
          newsletterSubscribers = dashboardNewsletterSubscribersRoutes
        }

    dashboardAirBreaksRoutes =
      DashboardAirBreaksRoutes
        { timeline = Dashboard.AirBreaks.Timeline.Get.handler,
          plan = Dashboard.AirBreaks.Plan.Get.handler,
          stationIds = dashboardStationIdsRoutes,
          psas = dashboardPsasRoutes,
          announcements = dashboardAnnouncementsRoutes,
          promos =
            DashboardPromosRoutes
              { list = Dashboard.AirBreaks.Promos.Get.handler,
                approvePost = Dashboard.AirBreaks.Promos.Id.Approve.Post.handler,
                rejectPost = Dashboard.AirBreaks.Promos.Id.Reject.Post.handler,
                delete = Dashboard.AirBreaks.Promos.Id.Delete.handler
              },
          underwriting = dashboardUnderwritingRoutes,
          underwriters =
            DashboardUnderwritersRoutes
              { list = Dashboard.AirBreaks.Underwriters.Get.handler,
                newPost = Dashboard.AirBreaks.Underwriters.New.Post.handler,
                editPost = Dashboard.AirBreaks.Underwriters.Id.Edit.Post.handler
              }
        }

    -- The staff break item sections run the same handlers. They differ only
    -- in the Section value, which carries the category and the URLs. The
    -- gate of each section is the role in its route types. See
    -- "API.Dashboard.AirBreaks.BreakItems.Shared".
    dashboardAnnouncementsRoutes =
      DashboardAnnouncementsRoutes
        { list = BreakItems.Shared.listHandler BreakItems.Shared.announcementSection,
          newGet = BreakItems.Shared.newGetHandler BreakItems.Shared.announcementSection,
          newPost = BreakItems.Shared.newPostHandler BreakItems.Shared.announcementSection,
          editGet = BreakItems.Shared.editGetHandler BreakItems.Shared.announcementSection,
          editPost = BreakItems.Shared.editPostHandler BreakItems.Shared.announcementSection,
          delete = BreakItems.Shared.deleteHandler BreakItems.Shared.announcementSection
        }

    dashboardPsasRoutes =
      DashboardPsasRoutes
        { list = BreakItems.Shared.listHandler BreakItems.Shared.psaSection,
          newGet = BreakItems.Shared.newGetHandler BreakItems.Shared.psaSection,
          newPost = BreakItems.Shared.newPostHandler BreakItems.Shared.psaSection,
          editGet = BreakItems.Shared.editGetHandler BreakItems.Shared.psaSection,
          editPost = BreakItems.Shared.editPostHandler BreakItems.Shared.psaSection,
          delete = BreakItems.Shared.deleteHandler BreakItems.Shared.psaSection
        }

    dashboardUnderwritingRoutes =
      DashboardUnderwritingRoutes
        { delivery = Dashboard.AirBreaks.Underwriting.Delivery.Get.handler,
          list = BreakItems.Shared.listHandler BreakItems.Shared.underwritingSection,
          newGet = BreakItems.Shared.newGetHandler BreakItems.Shared.underwritingSection,
          newPost = BreakItems.Shared.newPostHandler BreakItems.Shared.underwritingSection,
          editGet = BreakItems.Shared.editGetHandler BreakItems.Shared.underwritingSection,
          editPost = BreakItems.Shared.editPostHandler BreakItems.Shared.underwritingSection,
          delete = BreakItems.Shared.deleteHandler BreakItems.Shared.underwritingSection
        }

    dashboardNewsletterSubscribersRoutes =
      DashboardNewsletterSubscribersRoutes
        { list = Dashboard.NewsletterSubscribers.Get.handler,
          bulkGet = Dashboard.NewsletterSubscribers.Bulk.Get.handler,
          bulkPost = Dashboard.NewsletterSubscribers.Bulk.Post.handler,
          delete = Dashboard.NewsletterSubscribers.Delete.handler
        }

    dashboardStoreRoutes =
      DashboardStoreRoutes
        { products = dashboardStoreProductsRoutes,
          orders = dashboardStoreOrdersRoutes,
          settings = dashboardStoreSettingsRoutes
        }

    dashboardStoreProductsRoutes =
      DashboardStoreProductsRoutes
        { list = Dashboard.Store.Products.Get.handler,
          inlineCreate = Dashboard.Store.Products.Create.Post.handler,
          detail = Dashboard.Store.Products.Id.Get.handler,
          editGet = Dashboard.Store.Products.Id.Edit.Get.handler,
          editPost = Dashboard.Store.Products.Id.Edit.Post.handler,
          deactivate = Dashboard.Store.Products.Id.Deactivate.Post.handler
        }

    dashboardStoreSettingsRoutes =
      DashboardStoreSettingsRoutes
        { get = Dashboard.Store.Settings.Get.handler,
          post = Dashboard.Store.Settings.Post.handler
        }

    dashboardStoreOrdersRoutes =
      DashboardStoreOrdersRoutes
        { list = Dashboard.Store.Orders.Get.handler,
          detail = Dashboard.Store.Orders.Id.Get.handler,
          status = Dashboard.Store.Orders.Id.Status.Post.handler,
          notes = Dashboard.Store.Orders.Id.Notes.Post.handler,
          purchaseLabel = Dashboard.Store.Orders.Id.Label.Post.handler
        }

    dashboardInvitationsRoutes =
      DashboardInvitationsRoutes
        { list = Dashboard.Invitations.Get.handler,
          newGet = Dashboard.Invitations.New.Get.handler,
          newPost = Dashboard.Invitations.New.Post.handler,
          editGet = Dashboard.Invitations.Id.Edit.Get.handler,
          editPost = Dashboard.Invitations.Id.Edit.Post.handler,
          resendPost = Dashboard.Invitations.Id.Resend.Post.handler,
          regenerate = Dashboard.Invitations.Regenerate.handler,
          delete = Dashboard.Invitations.Delete.handler
        }

    dashboardAnalyticsRoutes =
      DashboardAnalyticsRoutes
        { get = Dashboard.Analytics.Get.handler
        }

    dashboardStreamStatusRoutes =
      DashboardStreamStatusRoutes
        { get = Dashboard.StreamStatus.Get.handler,
          restartIcecastPost = Dashboard.StreamStatus.Restart.Icecast.Post.handler,
          restartLiquidsoapPost = Dashboard.StreamStatus.Restart.Liquidsoap.Post.handler,
          stopStreamPost = Dashboard.StreamStatus.StopStream.Post.handler,
          startStreamPost = Dashboard.StreamStatus.StartStream.Post.handler
        }

    dashboardSitePagesRoutes =
      DashboardSitePagesRoutes
        { list = Dashboard.SitePages.Get.handler,
          editGet = Dashboard.SitePages.Slug.Edit.Get.handler,
          editPost = Dashboard.SitePages.Slug.Edit.Post.handler,
          historyGet = Dashboard.SitePages.Slug.History.Get.handler,
          revisionGet = Dashboard.SitePages.Slug.Revisions.Id.Get.handler,
          revisionRestorePost = Dashboard.SitePages.Slug.Revisions.Id.Restore.Post.handler
        }

    dashboardShowEpisodesRoutes =
      DashboardShowEpisodesRoutes
        { list = Dashboard.Shows.Slug.Episodes.Get.handler,
          newGet = Dashboard.Shows.Slug.Episodes.New.Get.handler,
          newPost = Dashboard.Shows.Slug.Episodes.New.Post.handler,
          detail = Dashboard.Shows.Slug.Episodes.Number.Get.handler,
          editGet = Dashboard.Shows.Slug.Episodes.Number.Edit.Get.handler,
          editPost = Dashboard.Shows.Slug.Episodes.Number.Edit.Post.handler,
          delete = Dashboard.Shows.Slug.Episodes.Number.Delete.handler,
          unarchive = Dashboard.Shows.Slug.Episodes.Number.Unarchive.Post.handler
        }

    dashboardShowBlogRoutes =
      DashboardShowBlogRoutes
        { list = Dashboard.Shows.Slug.Blog.Get.handler,
          detail = Dashboard.Shows.Slug.Blog.Id.Get.handler,
          newGet = Dashboard.Shows.Slug.Blog.New.Get.handler,
          newPost = Dashboard.Shows.Slug.Blog.New.Post.handler,
          editGet = Dashboard.Shows.Slug.Blog.Id.Edit.Get.handler,
          editPost = Dashboard.Shows.Slug.Blog.Id.Edit.Post.handler,
          delete = Dashboard.Shows.Slug.Blog.Id.Delete.handler
        }

    dashboardEventsRoutes =
      DashboardEventsRoutes
        { list = Dashboard.Events.Get.handler,
          newGet = Dashboard.Events.New.Get.handler,
          newPost = Dashboard.Events.New.Post.handler,
          detail = Dashboard.Events.Slug.Get.handler,
          editGet = Dashboard.Events.Slug.Edit.Get.handler,
          editPost = Dashboard.Events.Slug.Edit.Post.handler,
          delete = Dashboard.Events.Slug.Delete.handler,
          feature = Dashboard.Events.Slug.Feature.Post.handler
        }

    dashboardStationBlogRoutes =
      DashboardStationBlogRoutes
        { list = Dashboard.StationBlog.Get.handler,
          newGet = Dashboard.StationBlog.New.Get.handler,
          newPost = Dashboard.StationBlog.New.Post.handler,
          detail = Dashboard.StationBlog.Slug.Get.handler,
          editGet = Dashboard.StationBlog.Slug.Edit.Get.handler,
          editPost = Dashboard.StationBlog.Slug.Edit.Post.handler,
          delete = Dashboard.StationBlog.Slug.Delete.handler
        }

    dashboardShowsRoutes =
      DashboardShowsRoutes
        { list = Dashboard.Shows.Get.handler,
          newGet = Dashboard.Shows.New.Get.handler,
          newPost = Dashboard.Shows.New.Post.handler,
          detail = Dashboard.Shows.Slug.Get.handler,
          editGet = Dashboard.Shows.Slug.Edit.Get.handler,
          editPost = Dashboard.Shows.Slug.Edit.Post.handler,
          delete = Dashboard.Shows.Slug.Delete.handler,
          restorePost = Dashboard.Shows.Slug.Restore.Post.handler,
          episodes = dashboardShowEpisodesRoutes,
          blog = dashboardShowBlogRoutes,
          promos = dashboardShowPromosRoutes
        }

    dashboardShowPromosRoutes =
      DashboardShowPromosRoutes
        { list = Dashboard.Shows.Slug.Promos.Get.handler,
          newPost = Dashboard.Shows.Slug.Promos.New.Post.handler,
          delete = Dashboard.Shows.Slug.Promos.Id.Delete.handler
        }

    dashboardUsersRoutes =
      DashboardUsersRoutes
        { list = Dashboard.Users.Get.handler,
          detail = Dashboard.Users.Detail.Get.handler,
          editGet = Dashboard.Users.Edit.Get.handler,
          editPost = Dashboard.Users.Edit.Post.handler,
          suspendPost = Dashboard.Users.Suspend.Post.handler,
          unsuspendPost = Dashboard.Users.Unsuspend.Post.handler,
          resetPasswordPost = Dashboard.Users.ResetPassword.Post.handler,
          delete = Dashboard.Users.Delete.handler
        }

    uploadRoutes =
      UploadRoutes
        { audioPost = Uploads.Audio.Post.handler,
          audioOptions = Uploads.Audio.Post.optionsHandler
        }

    playoutRoutes =
      PlayoutRoutes
        { now = Playout.Now.Get.handler,
          played = Playout.Played.Post.handler
        }

    analyticsRoutes =
      AnalyticsRoutes
        { episodePlay = Analytics.EpisodePlay.Post.handler
        }

    storeRoutes =
      StoreRoutes
        { list = Store.List.Get.handler,
          product = Store.Products.Slug.Get.handler,
          cart = Store.Cart.Get.handler,
          checkout = Store.Checkout.Get.handler,
          orderConfirmation = Store.Orders.Confirmation.Get.handler
        }

    storeApiRoutes =
      StoreApiRoutes
        { cartValidate = Store.Cart.Validate.Post.handler,
          shippingRates = Store.ShippingRates.Post.handler,
          createSession = Store.Checkout.CreateSession.Post.handler
        }

    webhookRoutes =
      WebhookRoutes
        { stripe = Webhooks.Stripe.Post.handler,
          mailchimpGet = Webhooks.Mailchimp.Get.handler,
          mailchimpPost = Webhooks.Mailchimp.Post.handler
        }
