{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Notifications.New.Post.HandlerSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.New.Post.Handler (action)
import API.Dashboard.Notifications.New.Post.Route (NewMessageForm (..))
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Notification (..), StaffMessageData (..), decode)
import Hasql.Interpolate (OneColumn (..), interp, sql)
import Hasql.Statement qualified as Hasql
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (addTestShowHost, unwrapInsert)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (inbox)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Notifications.New.Post.Handler.action" $ do
      it "sends to all hosts: every Host, Staff, and Admin gets a row, and the result is the count" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "all_hosts"}) `shouldReturnCount` 4
        counts <- rowCounts cfg world
        counts `shouldBe` [1, 1, 1, 1, 0]

      it "sends to one role: 'Staff' reaches Staff and Admin, and no Host" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "role", nmfRole = Just "Staff"}) `shouldReturnCount` 2
        counts <- rowCounts cfg world
        counts `shouldBe` [1, 1, 0, 0, 0]

      it "sends to the hosts of a show: only a gets a row" $ \cfg -> do
        world <- setupWorld cfg
        let form = message {nmfAudience = "show", nmfShowId = Just (Shows.unId (wShowS world))}
        runAction cfg world form `shouldReturnCount` 1
        counts <- rowCounts cfg world
        counts `shouldBe` [0, 0, 1, 0, 0]

      it "stores the title and the body with spaces at the ends removed, and the display name of the sender" $ \cfg -> do
        world <- setupWorld cfg
        let form =
              message
                { nmfTitle = "  Studio closed \n",
                  nmfBody = "\r\n  Line one\r\nLine two  \r\n",
                  nmfAudience = "show",
                  nmfShowId = Just (Shows.unId (wShowS world))
                }
        runAction cfg world form `shouldReturnCount` 1
        rows <- inbox cfg (wHostA world)
        [decode (Notifications.mKind row) (Notifications.mPayload row) | row <- rows]
          `shouldBe` [ Right
                         ( StaffMessage
                             StaffMessageData
                               { smdTitle = "Studio closed",
                                 smdBody = "Line one\nLine two",
                                 smdSenderName = "Station Manager"
                               }
                         )
                     ]

      it "counts a line break of the body as one character" $ \cfg -> do
        world <- setupWorld cfg
        let body = Text.replicate 2500 "a" <> "\r\n" <> Text.replicate 2499 "a"
        runAction cfg world (message {nmfBody = body}) `shouldReturnCount` 4

      it "rejects a title of only white space" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfTitle = " \t\n "}) `shouldFailWith` "Enter a title."

      it "rejects a body of only white space" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfBody = " \r\n "}) `shouldFailWith` "Enter a message."

      it "rejects a title of 201 characters" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfTitle = Text.replicate 201 "t"})
          `shouldFailWith` "The title has a limit of 200 characters."

      it "rejects a body of 5001 characters" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfBody = Text.replicate 5001 "b"})
          `shouldFailWith` "The message has a limit of 5000 characters."

      it "rejects the role 'User' and an unknown role" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "role", nmfRole = Just "User"})
          `shouldFailWith` "Select a role."
        runAction cfg world (message {nmfAudience = "role", nmfRole = Just "Owner"})
          `shouldFailWith` "Select a role."
        runAction cfg world (message {nmfAudience = "role", nmfRole = Nothing})
          `shouldFailWith` "Select a role."

      it "rejects the audience 'show' with no show id" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "show", nmfShowId = Nothing})
          `shouldFailWith` "Select a show."

      it "rejects the id of an inactive show and an id that matches no show" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "show", nmfShowId = Just (Shows.unId (wShowInactive world))})
          `shouldFailWith` "Select a show."
        runAction cfg world (message {nmfAudience = "show", nmfShowId = Just 999999999})
          `shouldFailWith` "Select a show."
        notificationCount cfg >>= (`shouldBe` 0)

      it "rejects an unknown audience" $ \cfg -> do
        world <- setupWorld cfg
        runAction cfg world (message {nmfAudience = "everyone"})
          `shouldFailWith` "Select an audience."

      it "rejects an audience with no users, and writes no row" $ \cfg -> do
        world <- setupWorld cfg
        let form = message {nmfAudience = "show", nmfShowId = Just (Shows.unId (wShowT world))}
        runAction cfg world form `shouldFailWith` "This audience has no users."
        notificationCount cfg >>= (`shouldBe` 0)

--------------------------------------------------------------------------------
-- Fixtures

-- | The users and the shows of each test.
data World = World
  { -- | The sender, with the role Staff and the display name "Station Manager"
    wSender :: UserMetadata.Model,
    wAdmin :: User.Id,
    wHostA :: User.Id,
    wHostB :: User.Id,
    -- | A user with the role User
    wUser :: User.Id,
    -- | An active show with the host a
    wShowS :: Shows.Id,
    -- | An active show with no host
    wShowT :: Shows.Id,
    -- | An inactive show with the host b
    wShowInactive :: Shows.Id
  }

setupWorld :: TestDBConfig -> IO World
setupWorld cfg = do
  senderInsert <- mkUserInsert "sender" UserMetadata.Staff
  adminInsert <- mkUserInsert "admin" UserMetadata.Admin
  hostAInsert <- mkUserInsert "host-a" UserMetadata.Host
  hostBInsert <- mkUserInsert "host-b" UserMetadata.Host
  userInsert <- mkUserInsert "user" UserMetadata.User
  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      (_, sender) <- setupUserModels senderInsert {UserMetadata.uwmiDisplayName = mkDisplayNameUnsafe "Station Manager"}
      (admin, _) <- setupUserModels adminInsert
      (hostA, _) <- setupUserModels hostAInsert
      (hostB, _) <- setupUserModels hostBInsert
      (user, _) <- setupUserModels userInsert
      showS <- unwrapInsert (Shows.insertShow (Shows.Insert "Show S" "show-s" Nothing Nothing Shows.Active))
      showT <- unwrapInsert (Shows.insertShow (Shows.Insert "Show T" "show-t" Nothing Nothing Shows.Active))
      showInactive <- unwrapInsert (Shows.insertShow (Shows.Insert "Old Show" "old-show" Nothing Nothing Shows.Inactive))
      addTestShowHost showS (User.mId hostA)
      addTestShowHost showInactive (User.mId hostB)
      pure
        World
          { wSender = sender,
            wAdmin = User.mId admin,
            wHostA = User.mId hostA,
            wHostB = User.mId hostB,
            wUser = User.mId user,
            wShowS = showS,
            wShowT = showT,
            wShowInactive = showInactive
          }
    liftIO $ expectSetupRight dbResult

-- | A valid message to all hosts.
message :: NewMessageForm
message =
  NewMessageForm
    { nmfTitle = "Studio closed",
      nmfBody = "The studio is closed on Friday.",
      nmfAudience = "all_hosts",
      nmfRole = Nothing,
      nmfShowId = Nothing
    }

--------------------------------------------------------------------------------
-- Helpers

runAction :: TestDBConfig -> World -> NewMessageForm -> IO (Either HandlerError Int64)
runAction cfg world form = bracketAppM cfg $ runExceptT (action (wSender world) form)

shouldReturnCount :: IO (Either HandlerError Int64) -> Int64 -> IO ()
shouldReturnCount run expected =
  run >>= \case
    Right count -> count `shouldBe` expected
    Left err -> expectationFailure $ "Expected success, got " <> show err

shouldFailWith :: IO (Either HandlerError Int64) -> Text -> IO ()
shouldFailWith run expected =
  run >>= \case
    Left (ValidationError msg) -> msg `shouldBe` expected
    Left err -> expectationFailure $ "Expected ValidationError, got " <> show err
    Right count -> expectationFailure $ "Expected ValidationError, got the count " <> show count

-- | The number of inbox rows of the sender, the admin, host a, host b, and
-- the user, in that order.
rowCounts :: TestDBConfig -> World -> IO [Int]
rowCounts cfg world =
  traverse
    (fmap length . inbox cfg)
    [UserMetadata.mUserId (wSender world), wAdmin world, wHostA world, wHostB world, wUser world]

-- | The number of rows in the notifications table.
notificationCount :: TestDBConfig -> IO Int64
notificationCount cfg = do
  rows <-
    bracketAppM cfg (runDB (TRX.transaction TRX.ReadCommitted TRX.Read (TRX.statement () countStatement)))
      >>= expectSetupRight
  pure (sum (getOneColumn <$> rows))
  where
    countStatement :: Hasql.Statement () [OneColumn Int64]
    countStatement = interp False [sql| SELECT COUNT(*)::INT8 FROM notifications |]
