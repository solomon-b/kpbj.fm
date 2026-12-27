{-# LANGUAGE QuasiQuotes #-}

module Effects.Database.Tables.NotificationsSpec where

--------------------------------------------------------------------------------

import Control.Monad (forM_, replicateM)
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Notifications qualified as UUT
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Interpolate (interp, sql)
import Hasql.Statement qualified as Hasql
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Hedgehog (PropertyT, (===))
import Hedgehog.Internal.Property (forAllT)
import Test.Database.Helpers (insertTestUser)
import Test.Database.Monad (TestDBConfig, bracketConn, withTestDB)
import Test.Database.Property (act, arrange, assert, runs)
import Test.Database.Property.Assert (assertRight)
import Test.Gen.Tables.UserMetadata (userWithMetadataInsertGen)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "Effects.Database.Tables.Notifications" $ do
      describe "insert" $ do
        runs 3 . it "gives a recipient row to each user id in the list, and returns the count" $
          hedgehog . prop_insertRecipients
        runs 3 . it "reads the kind and the payload back unchanged" $
          hedgehog . prop_roundTrip
      describe "state table" $ do
        runs 3 . it "a new row has no closed_at and no read_at" $
          hedgehog . prop_newRow
        runs 3 . it "markClosed sets closed_at and not read_at" $
          hedgehog . prop_markClosed
        runs 3 . it "markRead sets closed_at and read_at" $
          hedgehog . prop_markRead
        runs 3 . it "markAllRead sets closed_at and read_at on every row of the user, and on no row of another user" $
          hedgehog . prop_markAllRead
        runs 3 . it "markRead after markClosed keeps the first closed_at" $
          hedgehog . prop_readKeepsClosed
        runs 3 . it "markClosed after markRead succeeds and keeps read_at" $
          hedgehog . prop_closeKeepsRead
        runs 3 . it "markRead two times keeps the first read_at" $
          hedgehog . prop_readTwice
        runs 3 . it "markClosed two times keeps the first closed_at" $
          hedgehog . prop_closeTwice
      describe "ownership" $ do
        runs 3 . it "markRead with the id of another user's notification gives Nothing and changes nothing" $
          hedgehog . prop_readOther
        runs 3 . it "markClosed with the id of another user's notification gives Nothing and changes nothing" $
          hedgehog . prop_closeOther
      describe "getCounts" $
        runs 3 . it "counts unread, unclosed, and total for one user" $
          hedgehog . prop_counts
      describe "getInbox" $ do
        runs 3 . it "returns the newest first" $
          hedgehog . prop_inboxOrder
        runs 3 . it "with the unread flag, leaves read rows out" $
          hedgehog . prop_inboxUnread
        runs 3 . it "with a cursor, returns only the rows of the user below the cursor, with the unread filter" $
          hedgehog . prop_inboxBefore
        runs 3 . it "returns an empty list for the cursor of the oldest row" $
          hedgehog . prop_inboxPastEnd
        runs 3 . it "with the unread filter, skips no unread row when rows of the first page become read" $
          hedgehog . prop_inboxNoSkip
      describe "getUnclosed" $
        runs 3 . it "returns only rows with no closed_at, newest first, up to the limit" $
          hedgehog . prop_unclosed
      describe "deleteOlderThan" $
        runs 3 . it "deletes an event older than the days and its recipient rows, and keeps a newer one" $
          hedgehog . prop_deleteOlder

--------------------------------------------------------------------------------
-- Helpers

-- | Run a transaction with three new hosts, roll it back, and check the result.
scenario ::
  TestDBConfig ->
  (User.Id -> User.Id -> User.Id -> TRX.Transaction a) ->
  (a -> PropertyT IO ()) ->
  PropertyT IO ()
scenario cfg body check =
  arrange (bracketConn cfg) $ do
    templates <- replicateM 3 (asHost <$> forAllT userWithMetadataInsertGen)
    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        ids <- traverse insertTestUser templates
        value <- case ids of
          [a, b, c] -> body a b c
          _ -> error "scenario: expected three users"
        TRX.condemn
        pure value
      assert $ assertRight result >>= check
  where
    asHost template = template {UserMetadata.uwmiUserRole = UserMetadata.Host}

-- | A payload with one field.
payloadOf :: Text -> Aeson.Value
payloadOf value = Aeson.object ["value" Aeson..= value]

-- | Notify one user and return the number of recipients.
notifyOne :: Text -> User.Id -> TRX.Transaction Int64
notifyOne kind userId =
  TRX.statement () (UUT.insert kind (payloadOf kind) [userId] [] [])

-- | The newest row of the inbox of a user.
newest :: User.Id -> TRX.Transaction UUT.Model
newest userId =
  TRX.statement () (UUT.getInbox userId False 1 Nothing) >>= \case
    [model] -> pure model
    _ -> error "newest: the inbox is empty"

-- | Set the two times of a row with a raw update.
setTimes :: User.Id -> UUT.Id -> Maybe UTCTime -> Maybe UTCTime -> TRX.Transaction ()
setTimes userId notificationId closedAt readAt =
  TRX.statement () $
    interp
      False
      [sql|
        UPDATE notification_recipients
        SET closed_at = #{closedAt}, read_at = #{readAt}
        WHERE user_id = #{userId} AND notification_id = #{notificationId}
      |]

-- | Make the event of kind @old@ 100 days old.
ageOld :: Hasql.Statement () ()
ageOld =
  interp
    False
    [sql|
      UPDATE notifications
      SET created_at = now() - INTERVAL '100 days'
      WHERE kind = 'old'
    |]

-- | A time in the past.
pastTime :: UTCTime
pastTime = UTCTime (fromGregorian 2026 1 1) 0

-- | The kinds of a list of rows.
kinds :: [UUT.Model] -> [Text]
kinds = fmap UUT.mKind

--------------------------------------------------------------------------------
-- insert

prop_insertRecipients :: TestDBConfig -> PropertyT IO ()
prop_insertRecipients cfg =
  scenario
    cfg
    ( \a b c -> do
        count <- TRX.statement () (UUT.insert "host_assigned" (payloadOf "x") [a, b] [] [])
        inboxA <- TRX.statement () (UUT.getInbox a False 10 Nothing)
        inboxB <- TRX.statement () (UUT.getInbox b False 10 Nothing)
        inboxC <- TRX.statement () (UUT.getInbox c False 10 Nothing)
        pure (count, length inboxA, length inboxB, length inboxC)
    )
    (=== (2, 1, 1, 0))

prop_roundTrip :: TestDBConfig -> PropertyT IO ()
prop_roundTrip cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- TRX.statement () (UUT.insert "host_assigned" payload [a] [] [])
        model <- newest a
        pure (UUT.mKind model, UUT.mPayload model)
    )
    (=== ("host_assigned", payload))
  where
    payload = Aeson.object ["show" Aeson..= ("Morning Show" :: Text), "days" Aeson..= (3 :: Int)]

--------------------------------------------------------------------------------
-- state table

prop_newRow :: TestDBConfig -> PropertyT IO ()
prop_newRow cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        pure (UUT.mClosedAt model, UUT.mReadAt model)
    )
    (=== (Nothing, Nothing))

prop_markClosed :: TestDBConfig -> PropertyT IO ()
prop_markClosed cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        result <- TRX.statement () (UUT.markClosed a (UUT.mId model))
        pure (fmap (\m -> (isJust (UUT.mClosedAt m), UUT.mReadAt m)) result)
    )
    (=== Just (True, Nothing))

prop_markRead :: TestDBConfig -> PropertyT IO ()
prop_markRead cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        result <- TRX.statement () (UUT.markRead a (UUT.mId model))
        pure (fmap (\m -> (isJust (UUT.mClosedAt m), isJust (UUT.mReadAt m))) result)
    )
    (=== Just (True, True))

prop_markAllRead :: TestDBConfig -> PropertyT IO ()
prop_markAllRead cfg =
  scenario
    cfg
    ( \a b _ -> do
        _ <- notifyOne "one" a
        _ <- notifyOne "two" a
        _ <- notifyOne "three" b
        TRX.statement () (UUT.markAllRead a)
        inboxA <- TRX.statement () (UUT.getInbox a False 10 Nothing)
        inboxB <- TRX.statement () (UUT.getInbox b False 10 Nothing)
        pure (fmap done inboxA, fmap done inboxB)
    )
    (=== ([(True, True), (True, True)], [(False, False)]))
  where
    done m = (isJust (UUT.mClosedAt m), isJust (UUT.mReadAt m))

-- | The row has an old @closed_at@. A read keeps it.
prop_readKeepsClosed :: TestDBConfig -> PropertyT IO ()
prop_readKeepsClosed cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        setTimes a (UUT.mId model) (Just pastTime) Nothing
        result <- TRX.statement () (UUT.markRead a (UUT.mId model))
        pure (fmap (\m -> (UUT.mClosedAt m, isJust (UUT.mReadAt m))) result)
    )
    (=== Just (Just pastTime, True))

-- | The row has an old @read_at@. A close keeps it.
prop_closeKeepsRead :: TestDBConfig -> PropertyT IO ()
prop_closeKeepsRead cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        setTimes a (UUT.mId model) (Just pastTime) (Just pastTime)
        result <- TRX.statement () (UUT.markClosed a (UUT.mId model))
        pure (fmap (\m -> (UUT.mClosedAt m, UUT.mReadAt m)) result)
    )
    (=== Just (Just pastTime, Just pastTime))

prop_readTwice :: TestDBConfig -> PropertyT IO ()
prop_readTwice cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        setTimes a (UUT.mId model) (Just pastTime) (Just pastTime)
        result <- TRX.statement () (UUT.markRead a (UUT.mId model))
        pure (fmap UUT.mReadAt result)
    )
    (=== Just (Just pastTime))

prop_closeTwice :: TestDBConfig -> PropertyT IO ()
prop_closeTwice cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        setTimes a (UUT.mId model) (Just pastTime) Nothing
        result <- TRX.statement () (UUT.markClosed a (UUT.mId model))
        pure (fmap UUT.mClosedAt result)
    )
    (=== Just (Just pastTime))

--------------------------------------------------------------------------------
-- ownership

prop_readOther :: TestDBConfig -> PropertyT IO ()
prop_readOther cfg =
  scenario
    cfg
    ( \a b _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        result <- TRX.statement () (UUT.markRead b (UUT.mId model))
        after <- newest a
        pure (result, UUT.mClosedAt after, UUT.mReadAt after)
    )
    (=== (Nothing, Nothing, Nothing))

prop_closeOther :: TestDBConfig -> PropertyT IO ()
prop_closeOther cfg =
  scenario
    cfg
    ( \a b _ -> do
        _ <- notifyOne "one" a
        model <- newest a
        result <- TRX.statement () (UUT.markClosed b (UUT.mId model))
        after <- newest a
        pure (result, UUT.mClosedAt after, UUT.mReadAt after)
    )
    (=== (Nothing, Nothing, Nothing))

--------------------------------------------------------------------------------
-- getCounts

-- | One new row, one closed row, and one read row.
prop_counts :: TestDBConfig -> PropertyT IO ()
prop_counts cfg =
  scenario
    cfg
    ( \a b _ -> do
        _ <- notifyOne "new" a
        _ <- notifyOne "closed" a
        closed <- newest a
        _ <- notifyOne "read" a
        read' <- newest a
        _ <- TRX.statement () (UUT.markClosed a (UUT.mId closed))
        _ <- TRX.statement () (UUT.markRead a (UUT.mId read'))
        _ <- notifyOne "other" b
        TRX.statement () (UUT.getCounts a)
    )
    (=== UUT.Counts 2 1 3)

--------------------------------------------------------------------------------
-- getInbox

prop_inboxOrder :: TestDBConfig -> PropertyT IO ()
prop_inboxOrder cfg =
  scenario
    cfg
    ( \a _ _ -> do
        mapM_ (`notifyOne` a) ["one", "two", "three"]
        kinds <$> TRX.statement () (UUT.getInbox a False 10 Nothing)
    )
    (=== ["three", "two", "one"])

prop_inboxUnread :: TestDBConfig -> PropertyT IO ()
prop_inboxUnread cfg =
  scenario
    cfg
    ( \a _ _ -> do
        mapM_ (`notifyOne` a) ["one", "two", "three"]
        middle <- (!! 1) <$> TRX.statement () (UUT.getInbox a False 10 Nothing)
        _ <- TRX.statement () (UUT.markRead a (UUT.mId middle))
        kinds <$> TRX.statement () (UUT.getInbox a True 10 Nothing)
    )
    (=== ["three", "one"])

-- | The rows of the two users alternate, so the ids of one user have gaps.
prop_inboxBefore :: TestDBConfig -> PropertyT IO ()
prop_inboxBefore cfg =
  scenario
    cfg
    ( \a b _ -> do
        forM_ ["one", "two", "three", "four"] $ \kind -> do
          _ <- notifyOne kind a
          notifyOne ("other " <> kind) b
        inbox <- TRX.statement () (UUT.getInbox a False 10 Nothing)
        let cursor = UUT.mId (inbox !! 1)
        _ <- TRX.statement () (UUT.markRead a (UUT.mId (inbox !! 3)))
        below <- TRX.statement () (UUT.getInbox a False 10 (Just cursor))
        belowUnread <- TRX.statement () (UUT.getInbox a True 10 (Just cursor))
        limited <- TRX.statement () (UUT.getInbox a False 1 (Just cursor))
        otherUser <- TRX.statement () (UUT.getInbox b False 10 (Just cursor))
        pure (kinds inbox, kinds below, kinds belowUnread, kinds limited, kinds otherUser)
    )
    ( ===
        ( ["four", "three", "two", "one"],
          ["two", "one"],
          ["two"],
          ["two"],
          ["other two", "other one"]
        )
    )

prop_inboxPastEnd :: TestDBConfig -> PropertyT IO ()
prop_inboxPastEnd cfg =
  scenario
    cfg
    ( \a _ _ -> do
        mapM_ (`notifyOne` a) ["one", "two", "three"]
        oldest <- last <$> TRX.statement () (UUT.getInbox a False 10 Nothing)
        TRX.statement () (UUT.getInbox a False 10 (Just (UUT.mId oldest)))
    )
    (=== [])

-- | The user reads two rows of the first page before the next page loads.
-- The next page must start after the last row of the first page.
prop_inboxNoSkip :: TestDBConfig -> PropertyT IO ()
prop_inboxNoSkip cfg =
  scenario
    cfg
    ( \a _ _ -> do
        mapM_ (`notifyOne` a) ["one", "two", "three", "four", "five", "six"]
        firstPage <- TRX.statement () (UUT.getInbox a True 3 Nothing)
        mapM_ (TRX.statement () . UUT.markRead a . UUT.mId) (take 2 firstPage)
        let cursor = UUT.mId (last firstPage)
        nextPage <- TRX.statement () (UUT.getInbox a True 3 (Just cursor))
        pure (kinds firstPage, kinds nextPage)
    )
    (=== (["six", "five", "four"], ["three", "two", "one"]))

--------------------------------------------------------------------------------
-- getUnclosed

prop_unclosed :: TestDBConfig -> PropertyT IO ()
prop_unclosed cfg =
  scenario
    cfg
    ( \a _ _ -> do
        mapM_ (`notifyOne` a) ["one", "two", "three"]
        middle <- (!! 1) <$> TRX.statement () (UUT.getInbox a False 10 Nothing)
        _ <- TRX.statement () (UUT.markClosed a (UUT.mId middle))
        everything <- TRX.statement () (UUT.getUnclosed a 10)
        limited <- TRX.statement () (UUT.getUnclosed a 1)
        pure (kinds everything, kinds limited)
    )
    (=== (["three", "one"], ["three"]))

--------------------------------------------------------------------------------
-- deleteOlderThan

prop_deleteOlder :: TestDBConfig -> PropertyT IO ()
prop_deleteOlder cfg =
  scenario
    cfg
    ( \a _ _ -> do
        _ <- notifyOne "old" a
        _ <- notifyOne "new" a
        TRX.statement () ageOld
        before <- TRX.statement () (UUT.countOlderThan 90)
        TRX.statement () (UUT.deleteOlderThan 90)
        after <- TRX.statement () (UUT.countOlderThan 90)
        inbox <- TRX.statement () (UUT.getInbox a False 10 Nothing)
        counts <- TRX.statement () (UUT.getCounts a)
        pure (before, after, kinds inbox, UUT.cTotal counts)
    )
    (=== (1, 0, ["new"], 1))
