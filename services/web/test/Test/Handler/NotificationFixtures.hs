-- | Test fixtures for the handlers of the notification routes.
module Test.Handler.NotificationFixtures
  ( setupHost,
    setupSession,
    deliverTo,
    inbox,
    staffMessage,
    hostAssigned,
  )
where

--------------------------------------------------------------------------------

import App.Auth (sessionCookieNameText)
import App.Config (Environment (..))
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Time (addUTCTime, getCurrentTime)
import Domain.Types.Cookie (Cookie (..))
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.ServerSessions qualified as ServerSessions
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (HostAssignedData (..), Notification (..), StaffMessageData (..), deliver, toUser)
import Hasql.Interpolate (getOneRow)
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Monad (TestDBConfig)
import Test.HUnit (assertFailure)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)

--------------------------------------------------------------------------------

-- | Create a host whose email starts with the name. Return the user id.
setupHost :: TestDBConfig -> Text -> IO User.Id
setupHost cfg name = do
  userInsert <- mkUserInsert name UserMetadata.Host
  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      (userModel, _) <- setupUserModels userInsert
      pure (User.mId userModel)
    liftIO $ expectSetupRight dbResult

-- | Create a user with the role and a session that is valid for one hour.
-- Return the user id and the session cookie of the development environment.
--
-- A suspended user stays in the role, so the effective role is @User@.
setupSession ::
  TestDBConfig ->
  -- | The start of the email
  Text ->
  UserMetadata.UserRole ->
  UserMetadata.SuspensionStatus ->
  IO (User.Id, Cookie)
setupSession cfg name role suspension = do
  userInsert <- mkUserInsert name role
  now <- getCurrentTime
  session <- bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      (userModel, _) <- setupUserModels userInsert
      when (suspension == UserMetadata.Suspended) $
        void $
          TRX.statement () (UserMetadata.suspendUser (User.mId userModel) "test suspension")
      getOneRow
        <$> TRX.statement
          ()
          ( ServerSessions.insertServerSession
              ServerSessions.ServerSessionInsert
                { ssiUserId = User.mId userModel,
                  ssiIpAddress = Nothing,
                  ssiUserAgent = Nothing,
                  ssiExpiresAt = addUTCTime 3600 now
                }
          )
    liftIO $ expectSetupRight dbResult
  pure (ServerSessions.mUserId session, Cookie (sessionCookieNameText Development <> "=" <> display (ServerSessions.mSessionId session)))

-- | Send the notification to one user. Return the id of the notification.
deliverTo :: TestDBConfig -> User.Id -> Notification -> IO Notifications.Id
deliverTo cfg userId notification = do
  delivered <- bracketAppM cfg $ deliver (toUser userId) notification
  count <- expectSetupRight delivered
  if count /= 1
    then assertFailure $ "Expected one recipient, got " <> show count
    else
      inbox cfg userId >>= \case
        row : _ -> pure (Notifications.mId row)
        [] -> assertFailure "The notification has no row"

-- | Every row of the user, newest first.
inbox :: TestDBConfig -> User.Id -> IO [Notifications.Model]
inbox cfg userId =
  bracketAppM cfg (execQuery (Notifications.getInbox userId False 50 Nothing)) >>= expectSetupRight

-- | A staff message with fixed text.
staffMessage :: Notification
staffMessage =
  StaffMessage
    StaffMessageData
      { smdTitle = "Studio closed",
        smdBody = "The studio is closed on Friday.",
        smdSenderName = "Station Manager"
      }

-- | A host assignment for the show @night-drive@.
hostAssigned :: Notification
hostAssigned =
  HostAssigned
    HostAssignedData
      { hadShowTitle = "Night Drive",
        hadShowSlug = "night-drive",
        hadTimeslot = Just "Fridays 8:00 PM"
      }
