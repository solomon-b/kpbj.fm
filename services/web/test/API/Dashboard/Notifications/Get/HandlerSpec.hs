module API.Dashboard.Notifications.Get.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Handler (loadPage)
import Control.Monad (replicateM_)
import Control.Monad.Trans.Except (runExceptT)
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Text (Text)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Notifications (Item (..), encodePayload, kindOf)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (setupHost, staffMessage)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Notifications.Get.Handler.loadPage" $ do
      it "takes the cursor from the last row of the page, also when that row does not decode" $ \cfg -> do
        host <- setupHost cfg "inbox-cursor-host"
        insertRows cfg host (kindOf staffMessage) (encodePayload staffMessage) 1
        insertRows cfg host "no_such_kind" (Aeson.object []) 1
        insertRows cfg host (kindOf staffMessage) (encodePayload staffMessage) 49
        rows <- allRows cfg host
        case reverse rows of
          oldest : bad : _ -> do
            (firstItems, firstCursor) <- runLoadPage cfg host Nothing
            length firstItems `shouldBe` 49
            firstCursor `shouldBe` Just (Notifications.mId bad)
            (nextItems, nextCursor) <- runLoadPage cfg host firstCursor
            fmap itemId nextItems `shouldBe` [Notifications.mId oldest]
            nextCursor `shouldBe` Nothing
          _ -> expectationFailure "Expected 51 rows"

      it "has no cursor when the rows fit on one page" $ \cfg -> do
        host <- setupHost cfg "inbox-one-page-host"
        insertRows cfg host (kindOf staffMessage) (encodePayload staffMessage) 50
        (items, cursor) <- runLoadPage cfg host Nothing
        length items `shouldBe` 50
        cursor `shouldBe` Nothing

--------------------------------------------------------------------------------
-- Helpers

-- | Insert rows for one user with a raw kind and payload.
insertRows :: TestDBConfig -> User.Id -> Text -> Aeson.Value -> Int -> IO ()
insertRows cfg userId kind payload count =
  replicateM_ count $
    bracketAppM cfg (execQuery (Notifications.insert kind payload [userId] [] []))
      >>= expectSetupRight
      >>= expectOne
  where
    expectOne :: Int64 -> IO ()
    expectOne recipients
      | recipients == 1 = pure ()
      | otherwise = expectationFailure ("Expected one recipient, got " <> show recipients)

-- | Every row of the user, newest first. The fixture @inbox@ stops at 50 rows.
allRows :: TestDBConfig -> User.Id -> IO [Notifications.Model]
allRows cfg userId =
  bracketAppM cfg (execQuery (Notifications.getInbox userId False 100 Nothing)) >>= expectSetupRight

runLoadPage :: TestDBConfig -> User.Id -> Maybe Notifications.Id -> IO ([Item], Maybe Notifications.Id)
runLoadPage cfg userId before =
  bracketAppM cfg (runExceptT (loadPage userId False before)) >>= \case
    Right result -> pure result
    Left err -> do
      expectationFailure ("Expected a page, got " <> show err)
      pure ([], Nothing)
