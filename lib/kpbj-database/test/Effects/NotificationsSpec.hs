{-# LANGUAGE QuasiQuotes #-}

module Effects.NotificationsSpec (spec) where

--------------------------------------------------------------------------------

import Control.Monad (forM_, replicateM, zipWithM)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Either (fromRight, isLeft)
import Data.Int (Int64)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (TimeOfDay (..), UTCTime (..), fromGregorian)
import Data.UUID qualified as UUID
import Data.UUID.V4 (nextRandom)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.ShowHost qualified as ShowHost
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications qualified as UUT
import Hasql.Interpolate (OneColumn (..), interp, sql)
import Hasql.Transaction qualified as TRX
import Hedgehog (PropertyT, forAll, (===))
import Hedgehog.Internal.Property (forAllT)
import Test.Database.Helpers (addTestShowHost, insertTestUser, unwrapInsert)
import Test.Database.Monad (TestDB, TestDBConfig, bracketConn, withTestDB)
import Test.Database.Property (act, arrange, assert, runs)
import Test.Gen.Notifications (notificationGen)
import Test.Gen.Tables.Shows (showInsertGen)
import Test.Gen.Tables.UserMetadata (userWithMetadataInsertGen)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

spec :: Spec
spec = do
  describe "Effects.Notifications codec" $ do
    runs 200 . it "decode (kindOf n) (encodePayload n) === Right n" $
      hedgehog prop_codecRoundTrip
    it "gives a Left for an unknown kind" $
      isLeft (UUT.decode "no_such_kind" (Aeson.object [])) `shouldBe` True
    it "gives a Left for each known kind with an empty payload" $
      forM_ ["host_assigned", "episode_missing", "staff_message"] $ \kind ->
        UUT.decode kind (Aeson.object []) `shouldSatisfy` isLeft
    it "gives a Left for a known kind with a payload of the wrong shape" $ do
      isLeft (UUT.decode "host_assigned" (Aeson.object ["value" .= True])) `shouldBe` True
      isLeft (UUT.decode "staff_message" Aeson.Null) `shouldBe` True
    it
      "writes the JSON keys of each payload as the stored format"
      pinnedPayloads
  withTestDB $
    describe "Effects.Notifications" $ do
      describe "Audience laws" $ do
        runs 3 . it "the recipients of x <> y are the union of the recipients of x and of y" $
          hedgehog . prop_union
        runs 3 . it "mempty has no recipients, and deliver writes no notifications row" $
          hedgehog . prop_mempty
        runs 3 . it "a user in two parts of an audience gets one row" $
          hedgehog . prop_oneRow
      describe "toRole" $ do
        runs 3 . it "toRole Staff reaches Staff and Admin, and not Host" $
          hedgehog . prop_toRoleStaff
        runs 3 . it "toRole User reaches no user with the role User" $
          hedgehog . prop_toRoleUser
      describe "recipients" $ do
        runs 3 . it "a suspended host gets no row from toUser, toRole, or toShowHosts" $
          hedgehog . prop_suspended
        runs 3 . it "a soft-deleted host gets no row" $
          hedgehog . prop_softDeleted
        runs 3 . it "a host who left the show (left_at set) gets no row from toShowHosts" $
          hedgehog . prop_leftShow
      describe "notify then read" $
        runs 3 . it "each recipient reads the notification back equal to the one sent, and another user reads nothing" $
          hedgehog . prop_notifyRead
      describe "decodeRows" $
        it
          "leaves out a row with an unknown kind and keeps the other rows in order"
          decodeRowsExample

--------------------------------------------------------------------------------
-- Codec

prop_codecRoundTrip :: PropertyT IO ()
prop_codecRoundTrip = do
  notification <- forAll notificationGen
  UUT.decode (UUT.kindOf notification) (UUT.encodePayload notification) === Right notification

-- | The keys and the kind texts are the stored format. A rename of a Haskell
-- field must fail this test.
pinnedPayloads :: IO ()
pinnedPayloads = do
  UUT.kindOf hostAssigned `shouldBe` "host_assigned"
  UUT.encodePayload hostAssigned
    `shouldBe` Aeson.object
      [ "showTitle" .= ("Morning Show" :: Text),
        "showSlug" .= ("morning-show" :: Text),
        "timeslot" .= ("Mon 8am" :: Text)
      ]
  UUT.kindOf episodeMissing `shouldBe` "episode_missing"
  UUT.encodePayload episodeMissing
    `shouldBe` Aeson.object
      [ "showTitle" .= ("Morning Show" :: Text),
        "showSlug" .= ("morning-show" :: Text),
        "showDate" .= ("2026-12-24" :: Text),
        "startTime" .= ("08:30:00" :: Text)
      ]
  UUT.kindOf staffMessage `shouldBe` "staff_message"
  UUT.encodePayload staffMessage
    `shouldBe` Aeson.object
      [ "title" .= ("Hello" :: Text),
        "body" .= ("Line one\nLine two" :: Text),
        "senderName" .= ("Staff Person" :: Text)
      ]
  where
    hostAssigned =
      UUT.HostAssigned
        UUT.HostAssignedData
          { UUT.hadShowTitle = "Morning Show",
            UUT.hadShowSlug = Slug "morning-show",
            UUT.hadTimeslot = Just "Mon 8am"
          }
    episodeMissing =
      UUT.EpisodeMissing
        UUT.EpisodeMissingData
          { UUT.emdShowTitle = "Morning Show",
            UUT.emdShowSlug = Slug "morning-show",
            UUT.emdShowDate = fromGregorian 2026 12 24,
            UUT.emdStartTime = TimeOfDay 8 30 0
          }
    staffMessage =
      UUT.StaffMessage
        UUT.StaffMessageData
          { UUT.smdTitle = "Hello",
            UUT.smdBody = "Line one\nLine two",
            UUT.smdSenderName = "Staff Person"
          }

--------------------------------------------------------------------------------
-- Fixture

-- | Six users and one show. The show has the host @fxHostB@.
data Fixture = Fixture
  { fxHostA :: User.Id,
    fxHostB :: User.Id,
    fxHostC :: User.Id,
    fxStaff :: User.Id,
    fxAdmin :: User.Id,
    fxPlain :: User.Id,
    fxShow :: Shows.Id
  }

-- | The users of the fixture.
fixtureUsers :: Fixture -> Set User.Id
fixtureUsers fx =
  Set.fromList [fxHostA fx, fxHostB fx, fxHostC fx, fxStaff fx, fxAdmin fx, fxPlain fx]

-- | Run a fixture property in a database.
withFixture :: TestDBConfig -> (Fixture -> TestDB (PropertyT IO ())) -> PropertyT IO ()
withFixture cfg body =
  arrange (bracketConn cfg) $ do
    templates <- replicateM 6 (forAllT userWithMetadataInsertGen)
    showInsert <- forAllT showInsertGen
    act $ setup templates showInsert >>= body

setup :: [UserMetadata.UserWithMetadataInsert] -> Shows.Insert -> TestDB Fixture
setup templates showInsert = do
  let roles = [Host, Host, Host, Staff, Admin, User]
  (ids, showId) <-
    orFail
      =<< runDBTransaction
        ( do
            ids <- zipWithM (\role t -> insertTestUser t {UserMetadata.uwmiUserRole = role}) roles templates
            showId <- unwrapInsert (Shows.insertShow showInsert)
            case ids of
              [_, b, _, _, _, _] -> addTestShowHost showId b
              _ -> error "setup: expected six users"
            pure (ids, showId)
        )
  case ids of
    [a, b, c, s, d, p] -> pure (Fixture a b c s d p showId)
    _ -> error "setup: expected six users"

orFail :: (Show e) => Either e a -> TestDB a
orFail = either (error . show) pure

-- | Deliver a notification with a new title. Return the recipients and the
-- number that 'deliver' reports.
--
-- The title is unique, so earlier deliveries in the same database do not
-- change the result.
recipientsAndCount :: UUT.Audience -> TestDB (Set User.Id, Int64)
recipientsAndCount audience = do
  tag <- liftIO (UUID.toText <$> nextRandom)
  count <-
    orFail
      =<< UUT.deliver
        audience
        (UUT.StaffMessage (UUT.StaffMessageData tag "body" "sender"))
  rows <-
    orFail
      =<< runDBTransaction
        ( TRX.statement () $
            interp
              False
              [sql|
                SELECT nr.user_id
                FROM notification_recipients nr
                JOIN notifications n ON n.id = nr.notification_id
                WHERE n.payload->>'title' = #{tag}
              |]
        )
  pure (Set.fromList (getOneColumn <$> rows), count)

recipients :: UUT.Audience -> TestDB (Set User.Id)
recipients = fmap fst . recipientsAndCount

-- | The recipients of an audience, limited to the users of the fixture.
fixtureRecipients :: Fixture -> UUT.Audience -> TestDB (Set User.Id)
fixtureRecipients fx audience =
  Set.intersection (fixtureUsers fx) <$> recipients audience

--------------------------------------------------------------------------------
-- Audience laws

prop_union :: TestDBConfig -> PropertyT IO ()
prop_union cfg =
  withFixture cfg $ \fx -> do
    let audiences = sampleAudiences fx
    results <-
      sequence
        [ do
            union <- recipients (x <> y)
            left <- recipients x
            right <- recipients y
            pure (union, Set.union left right)
        | x <- audiences,
          y <- audiences
        ]
    -- Host A is a recipient of the first audience, so the check has real rows.
    firstReach <- recipients (UUT.toUser (fxHostA fx))
    assert $ do
      firstReach === Set.singleton (fxHostA fx)
      mapM_ (uncurry (===)) results

-- | The audiences of the law test. The last one is empty.
sampleAudiences :: Fixture -> [UUT.Audience]
sampleAudiences fx =
  [ UUT.toUser (fxHostA fx),
    UUT.toUsers [fxHostA fx, fxHostB fx],
    UUT.toRole Host,
    UUT.toRole Admin,
    UUT.toShowHosts (fxShow fx),
    mempty
  ]

prop_mempty :: TestDBConfig -> PropertyT IO ()
prop_mempty cfg =
  withFixture cfg $ \_ -> do
    tag <- liftIO (UUID.toText <$> nextRandom)
    result <-
      UUT.deliver
        mempty
        (UUT.StaffMessage (UUT.StaffMessageData tag "body" "sender"))
    rows <-
      orFail
        =<< runDBTransaction
          ( TRX.statement () $
              interp
                False
                [sql|SELECT COUNT(*)::INT8 FROM notifications WHERE payload->>'title' = #{tag}|]
          )
    assert $ do
      fromRight (-1) result === 0
      fmap getOneColumn rows === [0 :: Int64]

prop_oneRow :: TestDBConfig -> PropertyT IO ()
prop_oneRow cfg =
  withFixture cfg $ \fx -> do
    -- The host B is in the user part, in the show part, and in the role part.
    let audience = UUT.toUser (fxHostB fx) <> UUT.toShowHosts (fxShow fx) <> UUT.toRole Host
    (reached, count) <- recipientsAndCount audience
    assert $ do
      Set.member (fxHostB fx) reached === True
      count === fromIntegral (Set.size reached)

--------------------------------------------------------------------------------
-- toRole

prop_toRoleStaff :: TestDBConfig -> PropertyT IO ()
prop_toRoleStaff cfg =
  withFixture cfg $ \fx -> do
    reached <- fixtureRecipients fx (UUT.toRole Staff)
    assert $ reached === Set.fromList [fxStaff fx, fxAdmin fx]

prop_toRoleUser :: TestDBConfig -> PropertyT IO ()
prop_toRoleUser cfg =
  withFixture cfg $ \fx -> do
    reached <- fixtureRecipients fx (UUT.toRole User)
    assert $
      reached
        === Set.fromList [fxHostA fx, fxHostB fx, fxHostC fx, fxStaff fx, fxAdmin fx]

--------------------------------------------------------------------------------
-- recipients

-- | The fixture users that three audiences reach: B alone, every Host, and the
-- hosts of the show.
reachOfThree :: Fixture -> TestDB (Set User.Id, Set User.Id, Set User.Id)
reachOfThree fx =
  (,,)
    <$> fixtureRecipients fx (UUT.toUser (fxHostB fx))
    <*> fixtureRecipients fx (UUT.toRole Host)
    <*> fixtureRecipients fx (UUT.toShowHosts (fxShow fx))

-- | The result of 'reachOfThree' when the host B is active. @toRole Host@
-- reaches the roles above Host too.
reachWithHostB :: Fixture -> (Set User.Id, Set User.Id, Set User.Id)
reachWithHostB fx =
  ( Set.singleton (fxHostB fx),
    Set.fromList [fxHostA fx, fxHostB fx, fxHostC fx, fxStaff fx, fxAdmin fx],
    Set.singleton (fxHostB fx)
  )

-- | The result of 'reachOfThree' when the host B gets no notification.
reachWithoutHostB :: Fixture -> (Set User.Id, Set User.Id, Set User.Id)
reachWithoutHostB fx =
  ( Set.empty,
    Set.fromList [fxHostA fx, fxHostC fx, fxStaff fx, fxAdmin fx],
    Set.empty
  )

prop_suspended :: TestDBConfig -> PropertyT IO ()
prop_suspended cfg =
  withFixture cfg $ \fx -> do
    before <- reachOfThree fx
    _ <- orFail =<< runDBTransaction (TRX.statement () (UserMetadata.suspendUser (fxHostB fx) "test"))
    after <- reachOfThree fx
    control <- fixtureRecipients fx (UUT.toUser (fxHostC fx))
    assert $ do
      before === reachWithHostB fx
      after === reachWithoutHostB fx
      control === Set.singleton (fxHostC fx)

prop_softDeleted :: TestDBConfig -> PropertyT IO ()
prop_softDeleted cfg =
  withFixture cfg $ \fx -> do
    before <- reachOfThree fx
    _ <- orFail =<< runDBTransaction (TRX.statement () (UserMetadata.softDeleteUser (fxHostB fx)))
    after <- reachOfThree fx
    assert $ do
      before === reachWithHostB fx
      after === reachWithoutHostB fx

prop_leftShow :: TestDBConfig -> PropertyT IO ()
prop_leftShow cfg =
  withFixture cfg $ \fx -> do
    before <- fixtureRecipients fx (UUT.toShowHosts (fxShow fx))
    _ <- orFail =<< runDBTransaction (TRX.statement () (ShowHost.removeShowHost (fxShow fx) (fxHostB fx)))
    after <- fixtureRecipients fx (UUT.toShowHosts (fxShow fx))
    -- The host stays a user, so the other parts still reach the host.
    byUser <- fixtureRecipients fx (UUT.toUser (fxHostB fx))
    assert $ do
      before === Set.singleton (fxHostB fx)
      after === Set.empty
      byUser === Set.singleton (fxHostB fx)

--------------------------------------------------------------------------------
-- notify then read

prop_notifyRead :: TestDBConfig -> PropertyT IO ()
prop_notifyRead cfg =
  arrange (bracketConn cfg) $ do
    templates <- replicateM 6 (forAllT userWithMetadataInsertGen)
    showInsert <- forAllT showInsertGen
    notification <- forAllT notificationGen
    act $ do
      fx <- setup templates showInsert
      UUT.notify (UUT.toUsers [fxHostA fx, fxHostB fx]) notification
      let readBack userId = do
            models <-
              orFail
                =<< runDBTransaction (TRX.statement () (Notifications.getInbox userId False 10 Nothing))
            fmap UUT.itemNotification <$> UUT.decodeRows models
      forA <- readBack (fxHostA fx)
      forB <- readBack (fxHostB fx)
      forC <- readBack (fxHostC fx)
      assert $ do
        forA === [notification]
        forB === [notification]
        forC === []

--------------------------------------------------------------------------------
-- decodeRows

decodeRowsExample :: TestDB ()
decodeRowsExample = do
  items <- UUT.decodeRows [good 1 "one", bad, good 3 "three"]
  liftIO $ fmap UUT.itemId items `shouldBe` [Notifications.Id 1, Notifications.Id 3]
  liftIO $
    fmap UUT.itemNotification items
      `shouldBe` [message "one", message "three"]
  where
    message title = UUT.StaffMessage (UUT.StaffMessageData title "body" "sender")
    good :: Int64 -> Text -> Notifications.Model
    good n title =
      Notifications.Model
        { Notifications.mId = Notifications.Id n,
          Notifications.mKind = UUT.kindOf (message title),
          Notifications.mPayload = UUT.encodePayload (message title),
          Notifications.mCreatedAt = UTCTime (fromGregorian 2026 1 1) 0,
          Notifications.mClosedAt = Nothing,
          Notifications.mReadAt = Nothing
        }
    bad = (good 2 "two") {Notifications.mKind = "no_such_kind"}
