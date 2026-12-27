module API.Dashboard.Notifications.Id.Read.Post.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Read.Post.Handler (action)
import App.Handler.Error (HandlerError (..))
import Control.Monad.Trans.Except (runExceptT)
import Data.Maybe (isJust)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Notifications (Item (..))
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (deliverTo, hostAssigned, inbox, setupHost, staffMessage)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Notifications.Id.Read.Post.Handler.action" $ do
      it "sets read_at and closed_at, and returns the item and the new counts" $ \cfg -> do
        host <- setupHost cfg "read-host"
        _ <- deliverTo cfg host hostAssigned
        notificationId <- deliverTo cfg host staffMessage
        runRead cfg host notificationId >>= \case
          Right (item, counts) -> do
            itemId item `shouldBe` notificationId
            itemNotification item `shouldBe` staffMessage
            itemReadAt item `shouldSatisfy` isJust
            counts `shouldBe` Notifications.Counts 1 1 2
          Left err -> expectationFailure $ "Expected success, got " <> show err
        rows <- inbox cfg host
        [(isJust (Notifications.mReadAt row), isJust (Notifications.mClosedAt row)) | row <- rows, Notifications.mId row == notificationId]
          `shouldBe` [(True, True)]

      it "gives NotFound for the id of another user's notification" $ \cfg -> do
        owner <- setupHost cfg "read-owner"
        other <- setupHost cfg "read-other"
        notificationId <- deliverTo cfg owner staffMessage
        runRead cfg other notificationId >>= \case
          Left (NotFound resource) -> resource `shouldBe` "Notification"
          Left err -> expectationFailure $ "Expected NotFound, got " <> show err
          Right result -> expectationFailure $ "Expected NotFound, got " <> show result
        rows <- inbox cfg owner
        fmap Notifications.mReadAt rows `shouldBe` [Nothing]

--------------------------------------------------------------------------------
-- Helpers

runRead :: TestDBConfig -> User.Id -> Notifications.Id -> IO (Either HandlerError (Item, Notifications.Counts))
runRead cfg userId notificationId = bracketAppM cfg $ runExceptT (action userId notificationId)
