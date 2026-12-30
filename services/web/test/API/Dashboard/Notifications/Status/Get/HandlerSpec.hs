module API.Dashboard.Notifications.Status.Get.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Close.Post.Handler qualified as Close
import API.Dashboard.Notifications.Status.Get.Handler (Status (..), action, handler)
import App.Handler.Error (HandlerError)
import Control.Monad (forM_, replicateM)
import Control.Monad.Trans.Except (runExceptT)
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Domain.Types.Cookie (Cookie)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Item (..))
import Lucid qualified
import Network.HTTP.Types (Header)
import Servant qualified
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (deliverTo, setupHost, setupSession, staffMessage)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $ do
    describe "API.Dashboard.Notifications.Status.Get.Handler.action" $ do
      it "counts the unread rows and returns the 3 newest unclosed rows, newest first" $ \cfg -> do
        host <- setupHost cfg "status-five"
        ids <- replicateM 5 (deliverTo cfg host staffMessage)
        runStatus cfg host >>= \case
          Right status -> do
            sUnread status `shouldBe` 5
            fmap itemId (sFloats status) `shouldBe` take 3 (reverse ids)
            sMore status `shouldBe` 2
          Left err -> expectationFailure $ "Expected success, got " <> show err

      it "has no floats and the right count after the user closes every row without reading" $ \cfg -> do
        host <- setupHost cfg "status-closed"
        ids <- replicateM 5 (deliverTo cfg host staffMessage)
        forM_ ids $ \notificationId ->
          bracketAppM cfg (runExceptT (Close.action host notificationId)) >>= \case
            Right () -> pure ()
            Left err -> expectationFailure $ "Expected the close to succeed, got " <> show err
        runStatus cfg host >>= \case
          Right status -> status `shouldBe` Status 5 [] 0
          Left err -> expectationFailure $ "Expected success, got " <> show err

      it "leaves out a row with an unknown kind and still returns the others" $ \cfg -> do
        host <- setupHost cfg "status-unknown"
        ids <- replicateM 4 (deliverTo cfg host staffMessage)
        inserted <- bracketAppM cfg $ execQuery (Notifications.insert "no_such_kind" (Aeson.object []) [host] [] [])
        _ <- expectSetupRight inserted
        runStatus cfg host >>= \case
          Right status -> do
            sUnread status `shouldBe` 5
            -- The three newest rows are the unknown row and two others. The
            -- unknown row gets no float, and it does not count as more.
            fmap itemId (sFloats status) `shouldBe` take 2 (reverse ids)
            sMore status `shouldBe` 2
          Left err -> expectationFailure $ "Expected success, got " <> show err

    describe "API.Dashboard.Notifications.Status.Get.Handler.handler" $ do
      it "gives the quiet answer for no cookie" $ \cfg ->
        runHandler cfg Nothing >>= shouldBeQuiet

      it "gives the quiet answer for a user with the role User and for a suspended Host" $ \cfg -> do
        (_, userCookie) <- setupSession cfg "status-user" UserMetadata.User UserMetadata.NotSuspended
        runHandler cfg (Just userCookie) >>= shouldBeQuiet
        (_, suspendedCookie) <- setupSession cfg "status-suspended" UserMetadata.Host UserMetadata.Suspended
        runHandler cfg (Just suspendedCookie) >>= shouldBeQuiet

      it "gives the link and the floats to a Host, with no HX-Reswap header" $ \cfg -> do
        (host, hostCookie) <- setupSession cfg "status-host" UserMetadata.Host UserMetadata.NotSuspended
        _ <- deliverTo cfg host staffMessage
        (headers, body) <- runHandler cfg (Just hostCookie)
        lookup "HX-Reswap" headers `shouldBe` Nothing
        body `shouldSatisfy` Text.isInfixOf ">1<"
        body `shouldSatisfy` Text.isInfixOf "id=\"notification-floats\""
        body `shouldSatisfy` Text.isInfixOf "Studio closed"

--------------------------------------------------------------------------------
-- Helpers

runStatus :: TestDBConfig -> User.Id -> IO (Either HandlerError Status)
runStatus cfg userId = bracketAppM cfg $ runExceptT (action userId)

-- | Run the handler. Return the headers and the body.
runHandler :: TestDBConfig -> Maybe Cookie -> IO ([Header], Text)
runHandler cfg cookie = do
  response <- bracketAppM cfg (handler cookie)
  pure
    ( Servant.getHeaders response,
      Lazy.toStrict (Lucid.renderText (Servant.getResponse response))
    )

-- | The quiet answer: an empty body and @HX-Reswap: none@.
shouldBeQuiet :: ([Header], Text) -> IO ()
shouldBeQuiet (headers, body) = do
  lookup "HX-Reswap" headers `shouldBe` Just "none"
  body `shouldBe` ""
