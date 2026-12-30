module API.Dashboard.Notifications.Id.Get.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Get.Handler (Opened (..), action, redirectTo)
import API.Links (dashboardShowEpisodesLinks)
import API.Types (DashboardShowEpisodesRoutes (..))
import App.Handler.Error (HandlerError (..))
import Control.Monad.Trans.Except (runExceptT)
import Data.Aeson qualified as Aeson
import Data.Maybe (isJust)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Notifications (Item (..))
import Servant qualified
import Servant.Links qualified as Links
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight, nonExistentId)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (deliverTo, hostAssigned, inbox, setupHost, staffMessage)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "API.Dashboard.Notifications.Id.Get.Handler.redirectTo" $
    it "answers 303 with the episode list path of the show in Location" $ do
      let response = redirectTo (dashboardShowEpisodesLinks.list "night-drive" Nothing)
      Servant.errHTTPCode response `shouldBe` 303
      Servant.errHeaders response `shouldBe` [("Location", "/dashboard/shows/night-drive/episodes")]
  withTestDB $
    describe "API.Dashboard.Notifications.Id.Get.Handler.action" $ do
      it "opens a staff message: gives OpenedMessage and sets read_at and closed_at" $ \cfg -> do
        host <- setupHost cfg "open-message"
        notificationId <- deliverTo cfg host staffMessage
        result <- runOpen cfg host notificationId
        case result of
          Right (OpenedMessage item) -> itemNotification item `shouldBe` staffMessage
          Right (OpenedEvent link) -> expectationFailure $ "Expected OpenedMessage, got a link to " <> show (Links.linkURI link)
          Left err -> expectationFailure $ "Expected OpenedMessage, got " <> show err
        expectReadAndClosed cfg host

      it "opens a host assignment: gives OpenedEvent with the episodes link of the show and sets both times" $ \cfg -> do
        host <- setupHost cfg "open-assignment"
        notificationId <- deliverTo cfg host hostAssigned
        result <- runOpen cfg host notificationId
        case result of
          Right (OpenedEvent link) ->
            Links.linkURI link `shouldBe` Links.linkURI (dashboardShowEpisodesLinks.list "night-drive" Nothing)
          Right (OpenedMessage item) -> expectationFailure $ "Expected OpenedEvent, got " <> show item
          Left err -> expectationFailure $ "Expected OpenedEvent, got " <> show err
        expectReadAndClosed cfg host

      it "gives NotFound for the id of another user's notification, and that row keeps no read_at" $ \cfg -> do
        owner <- setupHost cfg "open-owner"
        other <- setupHost cfg "open-other"
        notificationId <- deliverTo cfg owner staffMessage
        runOpen cfg other notificationId >>= expectNotFound
        rows <- inbox cfg owner
        fmap Notifications.mReadAt rows `shouldBe` [Nothing]
        fmap Notifications.mClosedAt rows `shouldBe` [Nothing]

      it "gives NotFound for an id that does not exist" $ \cfg -> do
        host <- setupHost cfg "open-missing"
        runOpen cfg host (Notifications.Id nonExistentId) >>= expectNotFound

      it "gives NotFound for a row with an unknown kind" $ \cfg -> do
        host <- setupHost cfg "open-unknown"
        inserted <- bracketAppM cfg $ execQuery (Notifications.insert "no_such_kind" (Aeson.object []) [host] [] [])
        _ <- expectSetupRight inserted
        inbox cfg host >>= \case
          [row] -> runOpen cfg host (Notifications.mId row) >>= expectNotFound
          other -> expectationFailure $ "Expected one row, got " <> show other

--------------------------------------------------------------------------------
-- Helpers

-- | Expect that the one row of the user has both times.
expectReadAndClosed :: TestDBConfig -> User.Id -> IO ()
expectReadAndClosed cfg userId = do
  rows <- inbox cfg userId
  length rows `shouldBe` 1
  fmap Notifications.mReadAt rows `shouldSatisfy` all isJust
  fmap Notifications.mClosedAt rows `shouldSatisfy` all isJust

runOpen :: TestDBConfig -> User.Id -> Notifications.Id -> IO (Either HandlerError Opened)
runOpen cfg userId notificationId = bracketAppM cfg $ runExceptT (action userId notificationId)

expectNotFound :: Either HandlerError Opened -> IO ()
expectNotFound = \case
  Left (NotFound resource) -> resource `shouldBe` "Notification"
  Left err -> expectationFailure $ "Expected NotFound, got " <> show err
  Right (OpenedMessage item) -> expectationFailure $ "Expected NotFound, got " <> show item
  Right (OpenedEvent link) -> expectationFailure $ "Expected NotFound, got a link to " <> show (Links.linkURI link)
