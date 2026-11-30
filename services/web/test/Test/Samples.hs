-- | Sample models for render tests. They need no database.
module Test.Samples
  ( sampleTime,
    sampleShow,
    sampleEpisode,
    sampleShowBlogPost,
    sampleSlot,
    sampleUserMetadata,
  )
where

--------------------------------------------------------------------------------

import Data.Time (DayOfWeek (..), UTCTime (..), fromGregorian)
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.FullName (mkFullNameUnsafe)
import Domain.Types.PostStatus (BlogPostStatus (..))
import Domain.Types.Slug (mkSlug)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata

--------------------------------------------------------------------------------

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 1 1) 0

-- | An active show with the title "Sample Show".
sampleShow :: Shows.Model
sampleShow =
  Shows.Show
    { Shows.id = Shows.Id 1,
      Shows.title = "Sample Show",
      Shows.slug = mkSlug "Sample Show",
      Shows.description = Nothing,
      Shows.logoUrl = Nothing,
      Shows.status = Shows.Active,
      Shows.createdAt = sampleTime,
      Shows.updatedAt = sampleTime,
      Shows.deletedAt = Nothing
    }

-- | Episode 1 of 'sampleShow', with no audio, no artwork, and no dates.
sampleEpisode :: Episodes.Model
sampleEpisode =
  Episodes.Episode
    { Episodes.id = Episodes.Id 1,
      Episodes.showId = Shows.Id 1,
      Episodes.description = Nothing,
      Episodes.episodeNumber = Episodes.EpisodeNumber 1,
      Episodes.audioFilePath = Nothing,
      Episodes.audioFileSize = Nothing,
      Episodes.audioMimeType = Nothing,
      Episodes.durationSeconds = Nothing,
      Episodes.artworkUrl = Nothing,
      Episodes.scheduleTemplateId = Nothing,
      Episodes.airDate = Nothing,
      Episodes.publishedAt = Nothing,
      Episodes.deletedAt = Nothing,
      Episodes.createdBy = User.Id 1,
      Episodes.createdAt = sampleTime,
      Episodes.updatedAt = sampleTime
    }

-- | A published post of 'sampleShow' with the title "Show News", with no
-- excerpt.
sampleShowBlogPost :: ShowBlogPosts.Model
sampleShowBlogPost =
  ShowBlogPosts.ShowBlogPost
    { ShowBlogPosts.id = ShowBlogPosts.Id 1,
      ShowBlogPosts.showId = Shows.Id 1,
      ShowBlogPosts.title = "Show News",
      ShowBlogPosts.slug = mkSlug "Show News",
      ShowBlogPosts.content = "The content of the post.",
      ShowBlogPosts.excerpt = Nothing,
      ShowBlogPosts.authorId = User.Id 1,
      ShowBlogPosts.status = Published,
      ShowBlogPosts.publishedAt = Just sampleTime,
      ShowBlogPosts.createdAt = sampleTime,
      ShowBlogPosts.updatedAt = sampleTime
    }

-- | The open slot of schedule template 7 of 'sampleShow' on the given day of
-- December 2025. It runs from 8 PM to 10 PM Pacific time.
sampleSlot ::
  -- | Day of December 2025. Use a day before the 31st.
  Int ->
  ShowSchedule.UpcomingShowDate
sampleSlot day =
  ShowSchedule.UpcomingShowDate
    { ShowSchedule.usdId = Shows.Id 1,
      ShowSchedule.usdTemplateId = ShowSchedule.TemplateId 7,
      ShowSchedule.usdShowDate = fromGregorian 2025 12 day,
      ShowSchedule.usdDayOfWeek = Sunday,
      -- 8 PM Pacific standard time is 4 AM UTC on the next day.
      ShowSchedule.usdStartTime = UTCTime (fromGregorian 2025 12 (day + 1)) (4 * 3600),
      ShowSchedule.usdEndTime = UTCTime (fromGregorian 2025 12 (day + 1)) (6 * 3600)
    }

-- | A host with the name "Test Host".
sampleUserMetadata :: UserMetadata.Model
sampleUserMetadata =
  UserMetadata.Model
    { UserMetadata.mId = UserMetadata.Id 1,
      UserMetadata.mUserId = User.Id 1,
      UserMetadata.mDisplayName = mkDisplayNameUnsafe "Test Host",
      UserMetadata.mFullName = mkFullNameUnsafe "Test Host",
      UserMetadata.mAvatarUrl = Nothing,
      UserMetadata.mUserRole = UserMetadata.Host,
      UserMetadata.mColorScheme = UserMetadata.Automatic,
      UserMetadata.mTheme = UserMetadata.DefaultTheme,
      UserMetadata.mSuspensionStatus = UserMetadata.NotSuspended
    }
