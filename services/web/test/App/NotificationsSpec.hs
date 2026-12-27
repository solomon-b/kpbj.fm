{-# LANGUAGE OverloadedStrings #-}

-- | Unit tests for "App.Notifications".
module App.NotificationsSpec (spec) where

--------------------------------------------------------------------------------

import App.Notifications (Rendered (..), destination, hasNotifications, render)
import Data.Text (Text)
import Data.Time (TimeOfDay (..), fromGregorian)
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.FullName (mkFullNameUnsafe)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications
  ( EpisodeMissingData (..),
    HostAssignedData (..),
    Notification (..),
    StaffMessageData (..),
  )
import Servant.Links qualified as Links
import Test.Hspec (Spec, describe, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  describe "App.Notifications" $ do
    describe "render" $ do
      it "renders HostAssigned" $
        render (hostAssigned (Just "Fridays 8:00 PM - 10:00 PM PT"))
          `shouldBe` Rendered
            "You are now a host of Night Drive"
            "Your timeslot is Fridays 8:00 PM - 10:00 PM PT."
            "Shows"
      it "renders HostAssigned with no timeslot" $
        body (render (hostAssigned Nothing))
          `shouldBe` "Your timeslot is not set."
      it "renders EpisodeMissing with the start time and no relative day" $
        render episodeMissing
          `shouldBe` Rendered
            "Night Drive has no episode for Friday, January 8"
            "The show airs at 8:00 PM. Upload the episode."
            "Episodes"
      it "renders StaffMessage unchanged with the source Station staff" $
        render (StaffMessage (StaffMessageData "A title" "A body" "Sam"))
          `shouldBe` Rendered "A title" "A body" "Station staff"
    describe "destination" $ do
      it "sends HostAssigned and EpisodeMissing to the episodes page" $ do
        show (Links.linkURI <$> destination (hostAssigned Nothing))
          `shouldBe` expectedUri
        show (Links.linkURI <$> destination episodeMissing)
          `shouldBe` expectedUri
      it "has no destination for StaffMessage" $
        show
          ( Links.linkURI
              <$> destination (StaffMessage (StaffMessageData "t" "b" "s"))
          )
          `shouldBe` "Nothing"
    describe "hasNotifications" $ do
      it "is true for Host, Staff, and Admin" $
        [hasNotifications (metadata role UserMetadata.NotSuspended) | role <- [UserMetadata.Host, UserMetadata.Staff, UserMetadata.Admin]]
          `shouldBe` [True, True, True]
      it "is false for the role User and for a suspended Admin" $ do
        hasNotifications (metadata UserMetadata.User UserMetadata.NotSuspended) `shouldBe` False
        hasNotifications (metadata UserMetadata.Admin UserMetadata.Suspended) `shouldBe` False
  where
    expectedUri :: String
    expectedUri = "Just dashboard/shows/night-drive/episodes"

hostAssigned :: Maybe Text -> Notification
hostAssigned timeslot =
  HostAssigned
    HostAssignedData
      { hadShowTitle = "Night Drive",
        hadShowSlug = Slug "night-drive",
        hadTimeslot = timeslot
      }

metadata :: UserMetadata.UserRole -> UserMetadata.SuspensionStatus -> UserMetadata.Model
metadata role suspension =
  UserMetadata.Model
    { UserMetadata.mId = UserMetadata.Id 1,
      UserMetadata.mUserId = User.Id 1,
      UserMetadata.mDisplayName = mkDisplayNameUnsafe "Test User",
      UserMetadata.mFullName = mkFullNameUnsafe "Test User",
      UserMetadata.mAvatarUrl = Nothing,
      UserMetadata.mUserRole = role,
      UserMetadata.mColorScheme = UserMetadata.Automatic,
      UserMetadata.mTheme = UserMetadata.DefaultTheme,
      UserMetadata.mSuspensionStatus = suspension
    }

episodeMissing :: Notification
episodeMissing =
  EpisodeMissing
    EpisodeMissingData
      { emdShowTitle = "Night Drive",
        emdShowSlug = Slug "night-drive",
        emdShowDate = fromGregorian 2027 1 8,
        emdStartTime = TimeOfDay 20 0 0
      }
