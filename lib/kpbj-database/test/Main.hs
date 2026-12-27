module Main where

--------------------------------------------------------------------------------

import Data.Maybe (fromMaybe)
import Domain.Types.CentsSpec qualified as Cents
import Domain.Types.FileUploadSpec qualified as FileUpload
import Domain.Types.RecurrenceSpec qualified as RecurrenceType
import Domain.Types.SlugSpec qualified as Slug
import Domain.Types.StorageBackendSpec qualified as StorageBackend
import Domain.Types.TimezoneSpec qualified as TimezoneType
import Effects.Database.RecurrenceSpec qualified as Recurrence
import Effects.Database.Tables.BlogPostsSpec qualified as BlogPosts
import Effects.Database.Tables.BlogTagsSpec qualified as BlogTags
import Effects.Database.Tables.BreakItemsSpec qualified as BreakItems
import Effects.Database.Tables.BreakPlansSpec qualified as BreakPlans
import Effects.Database.Tables.BreakWindowSpec qualified as BreakWindow
import Effects.Database.Tables.CurrentlyAiringSpec qualified as CurrentlyAiring
import Effects.Database.Tables.EmailSendsSpec qualified as EmailSends
import Effects.Database.Tables.EmailVerificationTokensSpec qualified as EmailVerificationTokens
import Effects.Database.Tables.EphemeralUploadsSpec qualified as EphemeralUploads
import Effects.Database.Tables.EpisodePlayEventsSpec qualified as EpisodePlayEvents
import Effects.Database.Tables.EpisodeTrackSpec qualified as EpisodeTrack
import Effects.Database.Tables.EpisodesSpec qualified as Episodes
import Effects.Database.Tables.EventImagesSpec qualified as EventImages
import Effects.Database.Tables.EventsSpec qualified as Events
import Effects.Database.Tables.HostInvitationSpec qualified as HostInvitation
import Effects.Database.Tables.ListenerSnapshotsSpec qualified as ListenerSnapshots
import Effects.Database.Tables.NewsletterSubscribersSpec qualified as NewsletterSubscribers
import Effects.Database.Tables.NotificationsSpec qualified as Notifications
import Effects.Database.Tables.OrderItemsSpec qualified as OrderItems
import Effects.Database.Tables.OrdersSpec qualified as Orders
import Effects.Database.Tables.PasswordResetTokensSpec qualified as PasswordResetTokens
import Effects.Database.Tables.PlaybackHistorySpec qualified as PlaybackHistory
import Effects.Database.Tables.ProductImagesSpec qualified as ProductImages
import Effects.Database.Tables.ProductOptionTypesSpec qualified as ProductOptionTypes
import Effects.Database.Tables.ProductVariantOptionsSpec qualified as ProductVariantOptions
import Effects.Database.Tables.ProductVariantsSpec qualified as ProductVariants
import Effects.Database.Tables.ProductsSpec qualified as Products
import Effects.Database.Tables.ShowBlogPostsSpec qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTagsSpec qualified as ShowBlogTags
import Effects.Database.Tables.ShowHostSpec qualified as ShowHost
import Effects.Database.Tables.ShowScheduleMissingEpisodesSpec qualified as ShowScheduleMissingEpisodes
import Effects.Database.Tables.ShowSchedulePastSlotsSpec qualified as ShowSchedulePastSlots
import Effects.Database.Tables.ShowScheduleSpec qualified as ShowSchedule
import Effects.Database.Tables.ShowTagsSpec qualified as ShowTags
import Effects.Database.Tables.ShowsSpec qualified as Shows
import Effects.Database.Tables.SitePageRevisionsSpec qualified as SitePageRevisions
import Effects.Database.Tables.SitePagesSpec qualified as SitePages
import Effects.Database.Tables.StagedUploadsSpec qualified as StagedUploads
import Effects.Database.Tables.StationIdsSpec qualified as StationIds
import Effects.Database.Tables.StoreSettingsSpec qualified as StoreSettings
import Effects.Database.Tables.UserMetadataSpec qualified as UserMetadata
import Effects.Database.Tables.UserRoleSpec qualified as UserRole
import Effects.NotificationsSpec qualified as NotificationsEffect
import System.Directory (getCurrentDirectory, makeAbsolute)
import System.Environment (lookupEnv, setEnv)
import System.FilePath ((</>))
import Test.Database.Setup (withTmpPG)
import Test.Hspec
import Test.Hspec.Api.Formatters.V3 (specdoc, useFormatter)
import Test.Hspec.Runner (Config (..), hspecWith)
import Test.Hspec.Runner qualified as TR
import Text.Read (readMaybe)

--------------------------------------------------------------------------------

main :: IO ()
main = do
  -- Set MIGRATIONS_DIR if not already set (migrations live in services/web/)
  mMigDir <- lookupEnv "MIGRATIONS_DIR"
  case mMigDir of
    Just _ -> pure ()
    Nothing -> do
      cwd <- getCurrentDirectory
      -- Walk up from lib/kpbj-database to project root, then into services/web/migrations
      let migrationsPath = cwd </> ".." </> ".." </> "services" </> "web" </> "migrations"
      absPath <- makeAbsolute migrationsPath
      setEnv "MIGRATIONS_DIR" absPath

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
    Cents.spec
    RecurrenceType.spec
    Slug.spec
    TimezoneType.spec
    StorageBackend.spec
    FileUpload.spec
    UserRole.spec

  -- Database-dependent tests
  withTmpPG $ hspecWith cfg $ parallel $ do
    -- SQL functions
    Recurrence.spec

    -- DB Models - Core Tables
    UserMetadata.spec
    Shows.spec
    Episodes.spec
    CurrentlyAiring.spec
    BreakWindow.spec
    BreakItems.spec
    BreakPlans.spec
    BlogPosts.spec
    BlogTags.spec
    Events.spec
    EventImages.spec
    ShowHost.spec
    ShowSchedule.spec
    ShowScheduleMissingEpisodes.spec
    ShowSchedulePastSlots.spec
    StagedUploads.spec

    -- DB Models - Tags
    ShowTags.spec
    ShowBlogTags.spec

    -- DB Models - Show Blog Posts
    ShowBlogPosts.spec

    -- DB Models - CRUD Tables
    EpisodeTrack.spec
    StationIds.spec
    EphemeralUploads.spec
    SitePages.spec
    SitePageRevisions.spec
    EpisodePlayEvents.spec
    ListenerSnapshots.spec
    NewsletterSubscribers.spec
    EmailSends.spec
    Notifications.spec
    NotificationsEffect.spec
    HostInvitation.spec

    -- DB Models - Special Tables
    PlaybackHistory.spec

    -- DB Models - Auth Tokens
    EmailVerificationTokens.spec
    PasswordResetTokens.spec

    -- DB Models - Store Tables
    Products.spec
    ProductImages.spec
    ProductVariants.spec
    ProductOptionTypes.spec
    ProductVariantOptions.spec
    StoreSettings.spec
    Orders.spec
    OrderItems.spec
