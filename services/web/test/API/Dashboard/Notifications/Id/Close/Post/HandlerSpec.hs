module API.Dashboard.Notifications.Id.Close.Post.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Close.Post.Handler (action)
import App.Handler.Error (HandlerError (..))
import Control.Monad.Trans.Except (runExceptT)
import Data.Maybe (isJust)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (deliverTo, inbox, setupHost, staffMessage)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Notifications.Id.Close.Post.Handler.action" $ do
      it "sets closed_at and not read_at" $ \cfg -> do
        host <- setupHost cfg "close-host"
        notificationId <- deliverTo cfg host staffMessage
        runClose cfg host notificationId >>= \case
          Right () -> pure ()
          Left err -> expectationFailure $ "Expected success, got " <> show err
        rows <- inbox cfg host
        [(isJust (Notifications.mClosedAt row), isJust (Notifications.mReadAt row)) | row <- rows]
          `shouldBe` [(True, False)]

      it "gives NotFound for the id of another user's notification" $ \cfg -> do
        owner <- setupHost cfg "close-owner"
        other <- setupHost cfg "close-other"
        notificationId <- deliverTo cfg owner staffMessage
        runClose cfg other notificationId >>= \case
          Left (NotFound resource) -> resource `shouldBe` "Notification"
          Left err -> expectationFailure $ "Expected NotFound, got " <> show err
          Right () -> expectationFailure "Expected NotFound, got success"
        rows <- inbox cfg owner
        fmap Notifications.mClosedAt rows `shouldBe` [Nothing]

--------------------------------------------------------------------------------
-- Helpers

runClose :: TestDBConfig -> User.Id -> Notifications.Id -> IO (Either HandlerError ())
runClose cfg userId notificationId = bracketAppM cfg $ runExceptT (action userId notificationId)
