module Main where

--------------------------------------------------------------------------------

import API.Archive.Get.HandlerSpec qualified as ArchiveGetHandler
import API.Blog.Get.HandlerSpec qualified as BlogGetHandler
import API.Blog.Post.Get.HandlerSpec qualified as BlogPostGetHandler
import API.Dashboard.AirBreaks.BreakItems.SharedSpec qualified as DashboardBreakItemsShared
import API.Dashboard.AirBreaks.Promos.Get.HandlerSpec qualified as DashboardPromosGetHandler
import API.Dashboard.AirBreaks.Promos.Id.Approve.Post.HandlerSpec qualified as DashboardPromosApproveHandler
import API.Dashboard.AirBreaks.Promos.Id.Reject.Post.HandlerSpec qualified as DashboardPromosRejectHandler
import API.Dashboard.AirBreaks.StationIds.Get.HandlerSpec qualified as DashboardStationIdsGetHandler
import API.Dashboard.AirBreaks.StationIds.Id.Delete.HandlerSpec qualified as DashboardStationIdsDeleteHandler
import API.Dashboard.AirBreaks.StationIds.New.Get.HandlerSpec qualified as DashboardStationIdsNewGetHandler
import API.Dashboard.AirBreaks.StationIds.New.Post.HandlerSpec qualified as DashboardStationIdsNewPostHandler
import API.Dashboard.AirBreaks.Timeline.Get.HandlerSpec qualified as DashboardAirBreaksTimelineHandler
import API.Dashboard.AirBreaks.Underwriters.New.Post.HandlerSpec qualified as DashboardUnderwritersNewPostHandler
import API.Dashboard.AirBreaks.Underwriting.Delivery.Get.HandlerSpec qualified as DashboardUnderwritingDeliveryHandler
import API.Dashboard.Analytics.Get.HandlerSpec qualified as AnalyticsHandler
import API.Dashboard.Analytics.Get.Templates.PageSpec qualified as AnalyticsPage
import API.Dashboard.Analytics.Get.TypesSpec qualified as AnalyticsTypes
import API.Dashboard.CurrentShow.Get.HandlerSpec qualified as DashboardCurrentShowGetHandler
import API.Dashboard.EmailSends.Get.TemplatesSpec qualified as EmailSendsTemplates
import API.Dashboard.EmptyStatesSpec qualified as DashboardEmptyStates
import API.Dashboard.EphemeralUploads.Get.HandlerSpec qualified as DashboardEphemeralUploadsGetHandler
import API.Dashboard.EphemeralUploads.Id.Delete.HandlerSpec qualified as DashboardEphemeralUploadsDeleteHandler
import API.Dashboard.EphemeralUploads.Id.Edit.Get.HandlerSpec qualified as DashboardEphemeralUploadsEditGetHandler
import API.Dashboard.EphemeralUploads.Id.Edit.Post.HandlerSpec qualified as DashboardEphemeralUploadsEditPostHandler
import API.Dashboard.EphemeralUploads.Id.Flag.Post.HandlerSpec qualified as DashboardEphemeralUploadsFlagHandler
import API.Dashboard.EphemeralUploads.Id.Unflag.Post.HandlerSpec qualified as DashboardEphemeralUploadsUnflagHandler
import API.Dashboard.EphemeralUploads.New.Get.HandlerSpec qualified as DashboardEphemeralUploadsNewGetHandler
import API.Dashboard.EphemeralUploads.New.Post.HandlerSpec qualified as DashboardEphemeralUploadsNewPostHandler
import API.Dashboard.Episodes.Redirect.HandlerSpec qualified as DashboardEpisodesRedirectHandler
import API.Dashboard.Events.Get.HandlerSpec qualified as DashboardEventsGetHandler
import API.Dashboard.Events.New.Get.HandlerSpec qualified as DashboardEventsNewGetHandler
import API.Dashboard.Events.New.Post.HandlerSpec qualified as DashboardEventsNewPostHandler
import API.Dashboard.Events.Slug.Delete.HandlerSpec qualified as DashboardEventsDeleteHandler
import API.Dashboard.Events.Slug.Edit.Get.HandlerSpec qualified as DashboardEventsEditGetHandler
import API.Dashboard.Events.Slug.Edit.Post.HandlerSpec qualified as DashboardEventsEditPostHandler
import API.Dashboard.Events.Slug.Feature.HandlerSpec qualified as DashboardEventsFeatureHandler
import API.Dashboard.Events.Slug.Get.HandlerSpec qualified as DashboardEventsSlugGetHandler
import API.Dashboard.Invitations.ConflictSpec qualified as DashboardInvitationsConflict
import API.Dashboard.Invitations.Id.Edit.Post.HandlerSpec qualified as DashboardInvitationsIdEditPostHandler
import API.Dashboard.Invitations.New.Post.HandlerSpec qualified as DashboardInvitationsNewPostHandler
import API.Dashboard.Invitations.Regenerate.HandlerSpec qualified as DashboardInvitationsRegenerateHandler
import API.Dashboard.MissingEpisodes.Get.HandlerSpec qualified as DashboardMissingEpisodesGetHandler
import API.Dashboard.Notifications.Get.HandlerSpec qualified as NotificationsInboxHandler
import API.Dashboard.Notifications.Get.TemplatesSpec qualified as NotificationsInboxTemplates
import API.Dashboard.Notifications.Id.Close.Post.HandlerSpec qualified as NotificationsCloseHandler
import API.Dashboard.Notifications.Id.Get.HandlerSpec qualified as NotificationsOpenHandler
import API.Dashboard.Notifications.Id.Get.TemplatesSpec qualified as NotificationsOpenTemplates
import API.Dashboard.Notifications.Id.Read.Post.HandlerSpec qualified as NotificationsReadHandler
import API.Dashboard.Notifications.New.Get.TemplatesSpec qualified as NotificationsNewTemplates
import API.Dashboard.Notifications.New.Post.HandlerSpec qualified as NotificationsNewHandler
import API.Dashboard.Notifications.Status.Get.HandlerSpec qualified as NotificationsStatusHandler
import API.Dashboard.Notifications.Status.Get.TemplatesSpec qualified as NotificationsStatusTemplates
import API.Dashboard.Profile.Edit.Get.HandlerSpec qualified as DashboardProfileEditGetHandler
import API.Dashboard.Profile.Edit.Post.HandlerSpec qualified as DashboardProfileEditPostHandler
import API.Dashboard.Shows.Get.HandlerSpec qualified as DashboardShowsGetHandler
import API.Dashboard.Shows.New.Get.HandlerSpec qualified as DashboardShowsNewGetHandler
import API.Dashboard.Shows.New.Post.HandlerSpec qualified as DashboardShowsNewPostHandler
import API.Dashboard.Shows.Slug.Blog.Get.HandlerSpec qualified as DashboardBlogsGetHandler
import API.Dashboard.Shows.Slug.Blog.Id.Delete.HandlerSpec qualified as DashboardBlogsDeleteHandler
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.HandlerSpec qualified as DashboardBlogsEditGetHandler
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.HandlerSpec qualified as DashboardBlogsEditPostHandler
import API.Dashboard.Shows.Slug.Blog.Id.Get.HandlerSpec qualified as DashboardBlogsSlugGetHandler
import API.Dashboard.Shows.Slug.Blog.Id.Get.TemplatesSpec qualified as ShowBlogDetailTemplates
import API.Dashboard.Shows.Slug.Blog.New.Get.HandlerSpec qualified as DashboardBlogsNewGetHandler
import API.Dashboard.Shows.Slug.Blog.New.Post.HandlerSpec qualified as DashboardBlogsNewPostHandler
import API.Dashboard.Shows.Slug.Delete.HandlerSpec qualified as DashboardShowsDeleteHandler
import API.Dashboard.Shows.Slug.Edit.Get.HandlerSpec qualified as DashboardShowsSlugEditGetHandler
import API.Dashboard.Shows.Slug.Edit.Post.HandlerSpec qualified as DashboardShowsEditPostHandler
import API.Dashboard.Shows.Slug.Edit.Post.ScheduleDiffSpec qualified as ScheduleDiff
import API.Dashboard.Shows.Slug.Episodes.Get.HandlerSpec qualified as DashboardEpisodesGetHandler
import API.Dashboard.Shows.Slug.Episodes.New.Get.TemplatesSpec qualified as EpisodeNewTemplates
import API.Dashboard.Shows.Slug.Episodes.New.Post.HandlerSpec qualified as DashboardShowsEpisodeNewPostHandler
import API.Dashboard.Shows.Slug.Episodes.Number.Delete.HandlerSpec qualified as DashboardEpisodesDeleteHandler
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.HandlerSpec qualified as EpisodeEditHandler
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.TemplatesSpec qualified as EpisodeEditTemplates
import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Post.HandlerSpec qualified as DashboardEpisodesEditPostHandler
import API.Dashboard.Shows.Slug.Episodes.Number.Get.HandlerSpec qualified as DashboardEpisodesSlugGetHandler
import API.Dashboard.Shows.Slug.Episodes.Number.Get.TemplatesSpec qualified as EpisodeDetailTemplates
import API.Dashboard.Shows.Slug.Get.HandlerSpec qualified as DashboardShowsSlugGetHandler
import API.Dashboard.Shows.Slug.Get.TemplatesSpec qualified as ShowDetailTemplates
import API.Dashboard.Shows.Slug.Promos.Id.Delete.HandlerSpec qualified as DashboardShowPromosDeleteHandler
import API.Dashboard.Shows.Slug.Promos.New.Post.HandlerSpec qualified as DashboardShowPromosNewPostHandler
import API.Dashboard.SitePages.Get.HandlerSpec qualified as DashboardSitePagesGetHandler
import API.Dashboard.SitePages.Slug.Edit.Get.HandlerSpec qualified as DashboardSitePagesEditGetHandler
import API.Dashboard.SitePages.Slug.Edit.Post.HandlerSpec qualified as DashboardSitePagesEditPostHandler
import API.Dashboard.SitePages.Slug.History.Get.HandlerSpec qualified as DashboardSitePagesHistoryGetHandler
import API.Dashboard.SitePages.Slug.Revisions.Id.Get.HandlerSpec qualified as DashboardSitePagesRevisionGetHandler
import API.Dashboard.SitePages.Slug.Revisions.Id.Restore.Post.HandlerSpec qualified as DashboardSitePagesRestorePostHandler
import API.Dashboard.StationBlog.Get.HandlerSpec qualified as DashboardStationBlogGetHandler
import API.Dashboard.StationBlog.New.Get.HandlerSpec qualified as DashboardStationBlogNewGetHandler
import API.Dashboard.StationBlog.New.Post.HandlerSpec qualified as DashboardStationBlogNewPostHandler
import API.Dashboard.StationBlog.Slug.Delete.HandlerSpec qualified as DashboardStationBlogDeleteHandler
import API.Dashboard.StationBlog.Slug.Edit.Get.HandlerSpec qualified as DashboardStationBlogEditGetHandler
import API.Dashboard.StationBlog.Slug.Edit.Post.HandlerSpec qualified as DashboardStationBlogEditPostHandler
import API.Dashboard.StationBlog.Slug.Get.HandlerSpec qualified as DashboardStationBlogSlugGetHandler
import API.Dashboard.StationBlog.Slug.Get.TemplatesSpec qualified as StationBlogDetailTemplates
import API.Dashboard.Users.Delete.HandlerSpec qualified as DashboardUsersDeleteHandler
import API.Dashboard.Users.Detail.Get.HandlerSpec qualified as DashboardUsersDetailGetHandler
import API.Dashboard.Users.Detail.Get.TemplatesSpec qualified as UserDetailTemplates
import API.Dashboard.Users.Edit.Get.HandlerSpec qualified as DashboardUsersEditGetHandler
import API.Dashboard.Users.Edit.Post.HandlerSpec qualified as DashboardUsersEditPostHandler
import API.Dashboard.Users.Get.HandlerSpec qualified as DashboardUsersGetHandler
import API.Dashboard.Users.Suspend.Post.HandlerSpec qualified as DashboardUsersSuspendHandler
import API.Dashboard.Users.Unsuspend.Post.HandlerSpec qualified as DashboardUsersUnsuspendHandler
import API.Events.Event.Get.HandlerSpec qualified as EventHandler
import API.Events.Get.HandlerSpec qualified as EventsHandler
import API.Get.HandlerSpec qualified as HomeHandler
import API.Invite.Token.Post.HandlerSpec qualified as InviteTokenPostHandler
import API.Newsletter.Subscribe.Post.HandlerSpec qualified as NewsletterSubscribeHandler
import API.Playout.Now.Get.HandlerSpec qualified as PlayoutNowGetHandler
import API.Playout.Played.Post.HandlerSpec qualified as PlayoutPlayedPostHandler
import API.Schedule.Get.HandlerSpec qualified as ScheduleHandler
import API.Shows.Get.HandlerSpec qualified as ShowsHandler
import API.Shows.Slug.Blog.Get.HandlerSpec qualified as ShowBlogHandler
import API.Shows.Slug.Blog.Post.Get.HandlerSpec qualified as ShowBlogPostHandler
import API.Shows.Slug.Episode.Get.HandlerSpec qualified as ShowEpisodeHandler
import API.Shows.Slug.Feed.Get.TemplatesSpec qualified as ShowFeedTemplates
import API.Shows.Slug.Get.HandlerSpec qualified as ShowDetailHandler
import API.Store.Cart.Validate.Post.HandlerSpec qualified as StoreCartValidateHandler
import API.Store.List.Get.HandlerSpec qualified as StoreListHandler
import API.Store.Products.Slug.Get.HandlerSpec qualified as StoreProductHandler
import API.Store.TypesSpec qualified as StoreTypes
import API.Stream.NowPlaying.Get.HandlerSpec qualified as StreamNowPlayingGetHandler
import API.Uploads.Audio.Post.HandlerSpec qualified as AudioUploadHandler
import API.User.ForgotPassword.Post.HandlerSpec qualified as UserForgotPasswordHandler
import API.User.Login.Post.HandlerSpec qualified as UserLoginHandler
import API.User.Register.Post.HandlerSpec qualified as UserRegisterHandler
import API.User.VerifyEmailResend.Post.HandlerSpec qualified as UserVerifyEmailResendHandler
import App.Auth.GateSpec qualified as Gate
import App.Auth.RolesSpec qualified as Roles
import App.BaseUrlSpec qualified as BaseUrl
import App.ClientIpSpec qualified as ClientIp
import App.CustomContextSpec qualified as CustomContext
import App.Dashboard.CurrentShowSpec qualified as CurrentShow
import App.Dashboard.ShowContextSpec qualified as ShowContext
import App.DomainsSpec qualified as Domains
import App.ErrorFormattersSpec qualified as ErrorFormatters
import App.FormFieldSpec qualified as FormField
import App.Handler.CombinatorsSpec qualified as Combinators
import App.Handler.ErrorSpec qualified as ErrorHandler
import App.NotificationsSpec qualified as Notifications
import App.PaginationSpec qualified as Pagination
import App.RequestLogSpec qualified as RequestLog
import Component.AudioPlayer.WaveformSpec qualified as WaveformPlayer
import Component.DashboardFrameSpec qualified as DashboardFrame
import Component.FlashSpec qualified as Flash
import Component.Form.HostSelectSpec qualified as HostSelect
import Component.ScheduleEditorSpec qualified as ScheduleEditor
import Data.Maybe (fromMaybe)
import Domain.AttendanceSpec qualified as Attendance
import Domain.BreakPlannerSpec qualified as BreakPlanner
import Domain.DayTimelineSpec qualified as DayTimeline
import Domain.EpisodeLengthSpec qualified as EpisodeLength
import Domain.Icecast.StatusSpec qualified as IcecastStatus
import Domain.TimelineSpec qualified as Timeline
import Domain.Types.PageSpec qualified as Page
import Effects.BreakPlanSpec qualified as BreakPlanEffects
import Effects.ContentSanitizationSpec qualified as ContentSanitization
import Effects.Database.UnderwritersSpec qualified as UnderwritersTable
import Effects.DiffSpec qualified as Diff
import Effects.Email.SendSpec qualified as EmailSend
import Effects.HostNotificationsSpec qualified as HostNotifications
import Effects.MarkdownSpec qualified as Markdown
import Effects.MimeTypeValidationSpec qualified as MimeTypeValidation
import Effects.StagedUploadsSpec qualified as StagedUploadsEffects
import Effects.TimelineSpec qualified as TimelineEffects
import Effects.TurnstileSpec qualified as TurnstileEffects
import Middleware.FlashSpec qualified as FlashMiddleware
import Middleware.ValidateEncodingSpec qualified as ValidateEncoding
import Store.Checkout.EmailsSpec qualified as StoreCheckoutEmails
import Store.Checkout.LogicSpec qualified as StoreCheckoutLogic
import Store.Checkout.ShippingErrorsSpec qualified as StoreCheckoutShippingErrors
import System.Environment (lookupEnv)
import Templates.MarkdownFieldsSpec qualified as MarkdownFields
import Templates.UploadHintsSpec qualified as UploadHints
import Test.Database.Setup (withTmpPG)
import Test.Hspec
import Test.Hspec.Api.Formatters.V3 (specdoc, useFormatter)
import Test.Hspec.Runner (Config (..), hspecWith)
import Test.Hspec.Runner qualified as TR
import Text.RSSSpec qualified as RSS
import Text.Read (readMaybe)

--------------------------------------------------------------------------------

main :: IO ()
main = do
  mText <- lookupEnv "TEST_CONCURRENCY"
  let maxResources :: Int
      maxResources = fromMaybe 4 (mText >>= readMaybe)
  let cfg =
        useFormatter ("specdoc", specdoc) $
          TR.defaultConfig
            { configConcurrentJobs = Just maxResources
            }

  -- Pure tests that don't need database
  hspecWith cfg $ parallel $ do
    AnalyticsHandler.spec
    AnalyticsPage.spec
    AnalyticsTypes.spec
    EmailSendsTemplates.spec
    NotificationsInboxTemplates.spec
    NotificationsOpenTemplates.spec
    NotificationsNewTemplates.spec
    NotificationsStatusTemplates.spec
    UserDetailTemplates.spec
    EpisodeDetailTemplates.spec
    EpisodeEditTemplates.spec
    DashboardEmptyStates.spec
    EpisodeNewTemplates.spec
    ShowBlogDetailTemplates.spec
    StationBlogDetailTemplates.spec
    ShowDetailTemplates.spec
    IcecastStatus.spec
    BaseUrl.spec
    ClientIp.spec
    CustomContext.spec
    ShowContext.spec
    Domains.spec
    Pagination.spec
    ErrorFormatters.spec
    FormField.spec
    Notifications.spec
    Roles.spec
    RequestLog.spec
    ScheduleDiff.spec
    WaveformPlayer.spec
    HostSelect.spec
    ScheduleEditor.spec
    DashboardFrame.spec
    Flash.spec
    ContentSanitization.spec
    Diff.spec
    Markdown.spec
    MarkdownFields.spec
    UploadHints.spec
    RSS.spec
    ShowFeedTemplates.spec
    MimeTypeValidation.spec
    StagedUploadsEffects.spec
    TurnstileEffects.spec
    AudioUploadHandler.spec
    Attendance.spec
    BreakPlanner.spec
    DayTimeline.spec
    EpisodeLength.spec
    Timeline.spec
    Page.spec
    StoreCheckoutEmails.spec
    StoreCheckoutLogic.spec
    StoreCheckoutShippingErrors.spec
    StoreTypes.spec
    FlashMiddleware.spec
    ValidateEncoding.spec

  -- Handler Integration Tests (database-dependent)
  withTmpPG $ hspecWith cfg $ parallel $ do
    Combinators.spec
    Gate.spec
    ErrorHandler.spec
    HomeHandler.spec
    PlayoutNowGetHandler.spec
    PlayoutPlayedPostHandler.spec
    StreamNowPlayingGetHandler.spec
    UnderwritersTable.spec
    BreakPlanEffects.spec
    TimelineEffects.spec
    EmailSend.spec
    HostNotifications.spec
    DashboardBreakItemsShared.spec
    DashboardPromosGetHandler.spec
    DashboardPromosApproveHandler.spec
    DashboardPromosRejectHandler.spec
    DashboardShowPromosNewPostHandler.spec
    DashboardShowPromosDeleteHandler.spec
    DashboardUnderwritersNewPostHandler.spec
    DashboardUnderwritingDeliveryHandler.spec
    DashboardAirBreaksTimelineHandler.spec
    EventsHandler.spec
    EventHandler.spec
    ShowsHandler.spec
    EpisodeEditHandler.spec
    DashboardEpisodesEditPostHandler.spec
    DashboardEpisodesDeleteHandler.spec
    DashboardEpisodesGetHandler.spec
    DashboardInvitationsConflict.spec
    DashboardInvitationsIdEditPostHandler.spec
    DashboardInvitationsNewPostHandler.spec
    DashboardInvitationsRegenerateHandler.spec
    NotificationsInboxHandler.spec
    NotificationsOpenHandler.spec
    NotificationsReadHandler.spec
    NotificationsCloseHandler.spec
    NotificationsNewHandler.spec
    NotificationsStatusHandler.spec
    InviteTokenPostHandler.spec
    DashboardEpisodesRedirectHandler.spec
    CurrentShow.spec
    DashboardCurrentShowGetHandler.spec
    DashboardEpisodesSlugGetHandler.spec
    DashboardShowsGetHandler.spec
    DashboardShowsNewGetHandler.spec
    DashboardShowsSlugGetHandler.spec
    DashboardShowsSlugEditGetHandler.spec
    DashboardShowsNewPostHandler.spec
    DashboardShowsEditPostHandler.spec
    DashboardShowsEpisodeNewPostHandler.spec
    DashboardShowsDeleteHandler.spec
    DashboardBlogsGetHandler.spec
    DashboardBlogsNewGetHandler.spec
    DashboardBlogsNewPostHandler.spec
    DashboardBlogsSlugGetHandler.spec
    DashboardBlogsEditGetHandler.spec
    DashboardBlogsEditPostHandler.spec
    DashboardBlogsDeleteHandler.spec
    ArchiveGetHandler.spec
    BlogGetHandler.spec
    BlogPostGetHandler.spec
    ScheduleHandler.spec
    ShowDetailHandler.spec
    ShowBlogHandler.spec
    ShowBlogPostHandler.spec
    ShowEpisodeHandler.spec
    DashboardStationBlogGetHandler.spec
    DashboardStationBlogNewGetHandler.spec
    DashboardStationBlogNewPostHandler.spec
    DashboardStationBlogSlugGetHandler.spec
    DashboardStationBlogEditGetHandler.spec
    DashboardStationBlogEditPostHandler.spec
    DashboardStationBlogDeleteHandler.spec
    DashboardEventsGetHandler.spec
    DashboardEventsNewGetHandler.spec
    DashboardEventsNewPostHandler.spec
    DashboardEventsSlugGetHandler.spec
    DashboardEventsEditGetHandler.spec
    DashboardEventsEditPostHandler.spec
    DashboardEventsDeleteHandler.spec
    DashboardEventsFeatureHandler.spec
    DashboardUsersGetHandler.spec
    DashboardUsersDetailGetHandler.spec
    DashboardUsersEditGetHandler.spec
    DashboardUsersEditPostHandler.spec
    DashboardUsersDeleteHandler.spec
    DashboardUsersSuspendHandler.spec
    DashboardUsersUnsuspendHandler.spec
    DashboardProfileEditGetHandler.spec
    DashboardProfileEditPostHandler.spec
    DashboardSitePagesGetHandler.spec
    DashboardSitePagesEditGetHandler.spec
    DashboardSitePagesEditPostHandler.spec
    DashboardSitePagesHistoryGetHandler.spec
    DashboardSitePagesRevisionGetHandler.spec
    DashboardSitePagesRestorePostHandler.spec
    DashboardEphemeralUploadsGetHandler.spec
    DashboardEphemeralUploadsNewGetHandler.spec
    DashboardEphemeralUploadsNewPostHandler.spec
    DashboardEphemeralUploadsEditGetHandler.spec
    DashboardEphemeralUploadsEditPostHandler.spec
    DashboardEphemeralUploadsDeleteHandler.spec
    DashboardEphemeralUploadsFlagHandler.spec
    DashboardEphemeralUploadsUnflagHandler.spec
    DashboardStationIdsGetHandler.spec
    DashboardStationIdsNewGetHandler.spec
    DashboardStationIdsNewPostHandler.spec
    DashboardStationIdsDeleteHandler.spec
    DashboardMissingEpisodesGetHandler.spec
    StoreListHandler.spec
    StoreProductHandler.spec
    StoreCartValidateHandler.spec
    UserLoginHandler.spec
    UserRegisterHandler.spec
    UserForgotPasswordHandler.spec
    UserVerifyEmailResendHandler.spec
    NewsletterSubscribeHandler.spec
