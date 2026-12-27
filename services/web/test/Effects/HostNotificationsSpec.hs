{-# LANGUAGE QuasiQuotes #-}

-- | Tests for the notification that "Effects.HostNotifications" creates.
--
-- The test monad has no SMTP configuration. 'Email.sendAsync' then writes a
-- skipped row to @email_sends@ and returns at once. No test sends an email,
-- and no test waits for one.
module Effects.HostNotificationsSpec (spec) where

--------------------------------------------------------------------------------

import Data.Int (Int64)
import Data.Text (Text)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.HostNotifications (sendHostAssignmentNotifications)
import Effects.Notifications (HostAssignedData (..), Notification (..), decode)
import Hasql.Interpolate (OneColumn (..), interp, sql)
import Hasql.Statement qualified as Hasql
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (inbox, setupHost, setupSession)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Samples (sampleShow)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "Effects.HostNotifications.sendHostAssignmentNotifications" $ do
      it "creates one HostAssigned notification for the hosts, with the title, the slug, and the timeslot of the show" $ \cfg -> do
        hostA <- setupHost cfg "host-a"
        hostB <- setupHost cfg "host-b"
        assign cfg [hostA, hostB]
        payloads cfg hostA >>= (`shouldBe` [Right hostAssigned])
        payloads cfg hostB >>= (`shouldBe` [Right hostAssigned])
        notificationCount cfg >>= (`shouldBe` 1)
        emailCount cfg >>= (`shouldBe` 2)

      it "creates no notification for an empty list of hosts" $ \cfg -> do
        assign cfg []
        notificationCount cfg >>= (`shouldBe` 0)
        emailCount cfg >>= (`shouldBe` 0)

      it "creates no row for a suspended host, and the other host still gets one" $ \cfg -> do
        hostA <- setupHost cfg "host-a"
        (suspended, _) <- setupSession cfg "host-s" UserMetadata.Host UserMetadata.Suspended
        assign cfg [hostA, suspended]
        payloads cfg hostA >>= (`shouldBe` [Right hostAssigned])
        payloads cfg suspended >>= (`shouldBe` [])
        notificationCount cfg >>= (`shouldBe` 1)

--------------------------------------------------------------------------------
-- Helpers

-- | The notification that the show and the timeslot of the tests make.
hostAssigned :: Notification
hostAssigned =
  HostAssigned
    HostAssignedData
      { hadShowTitle = "Sample Show",
        hadShowSlug = Shows.slug sampleShow,
        hadTimeslot = Just timeslot
      }

timeslot :: Text
timeslot = "Fridays 8:00 PM - 10:00 PM PT"

-- | Run the function under test for 'sampleShow'.
assign :: TestDBConfig -> [User.Id] -> IO ()
assign cfg = bracketAppM cfg . sendHostAssignmentNotifications sampleShow (Just timeslot)

-- | The decoded notifications in the inbox of the user.
payloads :: TestDBConfig -> User.Id -> IO [Either Text Notification]
payloads cfg userId = do
  rows <- inbox cfg userId
  pure [decode (Notifications.mKind row) (Notifications.mPayload row) | row <- rows]

-- | The number of rows in the notifications table.
notificationCount :: TestDBConfig -> IO Int64
notificationCount cfg = countRows cfg countStatement
  where
    countStatement :: Hasql.Statement () [OneColumn Int64]
    countStatement = interp False [sql| SELECT COUNT(*)::INT8 FROM notifications |]

-- | The number of rows in the @email_sends@ table.
emailCount :: TestDBConfig -> IO Int64
emailCount cfg = countRows cfg countStatement
  where
    countStatement :: Hasql.Statement () [OneColumn Int64]
    countStatement = interp False [sql| SELECT COUNT(*)::INT8 FROM email_sends |]

countRows :: TestDBConfig -> Hasql.Statement () [OneColumn Int64] -> IO Int64
countRows cfg statement = do
  rows <-
    bracketAppM cfg (runDB (TRX.transaction TRX.ReadCommitted TRX.Read (TRX.statement () statement)))
      >>= expectSetupRight
  pure (sum (getOneColumn <$> rows))
