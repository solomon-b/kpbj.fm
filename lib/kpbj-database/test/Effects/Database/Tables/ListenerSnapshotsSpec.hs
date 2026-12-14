-- | Tests for the listener snapshot queries and the hourly rollup.
--
-- The queries group snapshots in station time. A snapshot near midnight UTC
-- is on the previous day in Los Angeles, and the offset changes at the end
-- of daylight saving time on 2026-11-01.
module Effects.Database.Tables.ListenerSnapshotsSpec where

--------------------------------------------------------------------------------

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int32)
import Data.Time (Day, UTCTime (..), addUTCTime, fromGregorian)
import Domain.Types.Timezone (startOfPacificDay)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.ListenerSnapshots qualified as UUT
import Hasql.Statement qualified as Hasql
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Hedgehog (MonadGen, PropertyT, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Internal.Property (forAllT)
import Hedgehog.Range qualified as Range
import Test.Database.Monad (TestDBConfig, bracketConn, withTestDB)
import Test.Database.Property (act, arrange, assert, runs)
import Test.Database.Property.Assert (assertRight)
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldNotSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "Effects.Database.Tables.ListenerSnapshots" $ do
      describe "getHourlyHeatmap" $ do
        forM_ spans $ \(name, span') -> describe name $ do
          it "averages snapshots in one Pacific hour after the end of DST" (standardTime span')
          it "puts a snapshot near midnight UTC in the Pacific day before DST ends" (daylightTime span')
        it "leaves out snapshots after the end of the window" windowEnd
        it "leaves out snapshots after the last Pacific day" lastDay
      describe "getPeakInRange and getAverageInRange" $
        forM_ emptySpans $ \(name, span') ->
          it ("return Nothing for a " <> name <> " with no snapshots") (emptySpan span')
      describe "getSnapshotBuckets" $ do
        it "starts each day bucket at midnight Pacific" dailyBuckets
        it "averages the snapshots of each hour" hourlyBuckets
      describe "the hourly rollup" $
        runs 30 . it "gives the same peak, average, and heatmap as the raw snapshots" $
          hedgehog . prop_rollupMatchesRaw

--------------------------------------------------------------------------------

-- | The same snapshots, read from the raw rows and from the rollup.
spans :: [(String, UUT.Span)]
spans =
  [ ("Window", UUT.Window (utc 2026 10 1) (utc 2026 12 1)),
    ("PacificDays", UUT.PacificDays (day 2026 10 1) (day 2026 11 30))
  ]

-- | Spans in December 2026, after every fixture snapshot.
emptySpans :: [(String, UUT.Span)]
emptySpans =
  [ ("Window", UUT.Window (utc 2026 12 1) (utc 2027 1 1)),
    ("PacificDays", UUT.PacificDays (day 2026 12 1) (day 2026 12 31))
  ]

-- | The aggregates return one row with a NULL value when the span has no
-- snapshots.
emptySpan :: UUT.Span -> TestDBConfig -> IO ()
emptySpan span' cfg = do
  peak <- withSnapshots cfg (UUT.getPeakInRange span')
  avg <- withSnapshots cfg (UUT.getAverageInRange span')
  (peak, avg) `shouldBe` (Nothing, Nothing)

-- | Two snapshots at 03:30 and 03:45 UTC on Tuesday 2026-11-17 are at 19:30
-- and 19:45 PST on Monday.
standardTime :: UUT.Span -> TestDBConfig -> IO ()
standardTime span' cfg = do
  rows <- withSnapshots cfg (UUT.getHourlyHeatmap span')
  rows `shouldContain` [UUT.HeatmapRow 1 19 5.0]

-- | A snapshot at 06:10 UTC on Saturday 2026-10-31 is at 23:10 PDT on
-- Friday.
daylightTime :: UUT.Span -> TestDBConfig -> IO ()
daylightTime span' cfg = do
  rows <- withSnapshots cfg (UUT.getHourlyHeatmap span')
  rows `shouldContain` [UUT.HeatmapRow 5 23 10.0]

-- | A window that ends before 2026-11-17 UTC has no Monday 19:00 cell.
windowEnd :: TestDBConfig -> IO ()
windowEnd cfg = do
  rows <- withSnapshots cfg (UUT.getHourlyHeatmap (UUT.Window (utc 2026 10 1) (utc 2026 11 17)))
  rows `shouldNotSatisfy` any (\r -> r.weekday == 1 && r.hour == 19)

-- | Days that end on Sunday 2026-11-15 have no Monday 19:00 cell.
lastDay :: TestDBConfig -> IO ()
lastDay cfg = do
  rows <- withSnapshots cfg (UUT.getHourlyHeatmap (UUT.PacificDays (day 2026 10 1) (day 2026 11 15)))
  rows `shouldNotSatisfy` any (\r -> r.weekday == 1 && r.hour == 19)

-- | The snapshot at 23:10 PDT on 2026-10-30 is in the bucket that starts at
-- 07:00 UTC. The two snapshots on the evening of 2026-11-16 PST are in the
-- bucket that starts at 08:00 UTC.
dailyBuckets :: TestDBConfig -> IO ()
dailyBuckets cfg = do
  rows <- withSnapshots cfg (UUT.getSnapshotBuckets (UUT.DailySeries (day 2026 10 1) (day 2026 11 30)))
  rows `shouldBe` [(10.0, utcAt 2026 10 30 7), (5.0, utcAt 2026 11 16 8)]

-- | Each hour bucket starts on the hour.
hourlyBuckets :: TestDBConfig -> IO ()
hourlyBuckets cfg = do
  rows <- withSnapshots cfg (UUT.getSnapshotBuckets (UUT.HourlySeries (day 2026 10 1) (day 2026 11 30)))
  rows `shouldBe` [(10.0, utcAt 2026 10 31 6), (5.0, utcAt 2026 11 17 3)]

--------------------------------------------------------------------------------

-- | For random snapshots in October and November 2026, the rollup queries on
-- 'UUT.PacificDays' give the same results as the raw queries on the
-- 'UUT.Window' with the same bounds.
prop_rollupMatchesRaw :: TestDBConfig -> PropertyT IO ()
prop_rollupMatchesRaw cfg = do
  arrange (bracketConn cfg) $ do
    snapshots <- forAllT (Gen.list (Range.linear 1 60) genSnapshot)

    act $ do
      result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
        forM_ snapshots $ \(count, recordedAt) ->
          TRX.statement () (UUT.insertSnapshot count recordedAt)
        let raw = UUT.Window (startOfPacificDay firstDay) (startOfPacificDay (succ lastDay'))
            rollup = UUT.PacificDays firstDay lastDay'
            query span' =
              (,,)
                <$> TRX.statement () (UUT.getPeakInRange span')
                <*> TRX.statement () (UUT.getAverageInRange span')
                <*> TRX.statement () (UUT.getHourlyHeatmap span')
        rows <- (,) <$> query raw <*> query rollup
        TRX.condemn
        pure rows

      assert $ do
        (fromRaw, fromRollup) <- assertRight result
        fromRollup === fromRaw
  where
    firstDay = day 2026 10 1
    lastDay' = day 2026 11 30

-- | A listener count and a time in the 61 Pacific days from 2026-10-01.
genSnapshot :: (MonadGen m) => m (Int32, UTCTime)
genSnapshot = do
  count <- Gen.int32 (Range.linear 0 200)
  offset <- Gen.int (Range.linear 0 (61 * 86400 - 1))
  pure (count, addUTCTime (fromIntegral offset) (startOfPacificDay (day 2026 10 1)))

--------------------------------------------------------------------------------

-- | Insert the fixture snapshots, run the query, and roll back.
withSnapshots :: TestDBConfig -> Hasql.Statement () a -> IO a
withSnapshots cfg statement = bracketConn cfg $ do
  result <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
    TRX.statement () (UUT.insertSnapshot 4 (utcAtMinute 2026 11 17 3 30))
    TRX.statement () (UUT.insertSnapshot 6 (utcAtMinute 2026 11 17 3 45))
    TRX.statement () (UUT.insertSnapshot 10 (utcAtMinute 2026 10 31 6 10))
    rows <- TRX.statement () statement
    TRX.condemn
    pure rows
  either (\err -> error $ "DB error: " <> show err) (liftIO . pure) result

day :: Integer -> Int -> Int -> Day
day = fromGregorian

utc :: Integer -> Int -> Int -> UTCTime
utc y m d = utcAt y m d 0

-- | A time on the hour in UTC.
utcAt :: Integer -> Int -> Int -> Int -> UTCTime
utcAt y m d h = utcAtMinute y m d h 0

-- | A time in UTC.
utcAtMinute :: Integer -> Int -> Int -> Int -> Int -> UTCTime
utcAtMinute y m d h mi = UTCTime (fromGregorian y m d) (fromIntegral (h * 3600 + mi * 60))
