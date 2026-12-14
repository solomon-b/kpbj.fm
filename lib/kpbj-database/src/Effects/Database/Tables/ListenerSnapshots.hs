{-# LANGUAGE QuasiQuotes #-}

-- | Database queries for @listener_snapshots@ and its hourly rollup
-- @listener_snapshot_hours@.
--
-- The listener-snapshots systemd job writes one snapshot each minute with
-- 'insertSnapshot'. The analytics dashboard reads the aggregates.
--
-- A 'Span' of whole Pacific days reads the rollup, which has one row for each
-- hour. A 'Window' that can start or end within an hour reads the raw
-- snapshots. Both give the same result for the same snapshots.
module Effects.Database.Tables.ListenerSnapshots
  ( -- * Types
    Span (..),
    Series (..),
    seriesSpan,
    HeatmapRow (..),

    -- * Inserts
    insertSnapshot,

    -- * Queries
    getSnapshotBuckets,
    getPeakInRange,
    getAverageInRange,
    getHourlyHeatmap,
  )
where

--------------------------------------------------------------------------------

import Data.Int (Int32, Int64)
import Data.Text.Display (Display, RecordInstance (..))
import Data.Time (Day, UTCTime, addDays)
import Domain.Types.Timezone (startOfPacificDay)
import GHC.Generics (Generic)
import Hasql.Interpolate (DecodeRow, OneColumn (..), interp, sql)
import Hasql.Statement qualified as Hasql

--------------------------------------------------------------------------------
-- Types

-- | The snapshots that a query aggregates.
data Span
  = -- | The snapshots from the first time up to the second time. The queries
    -- read the raw snapshots.
    Window UTCTime UTCTime
  | -- | The snapshots on the days from the first day to the last day in
    -- station time (@America/Los_Angeles@). The queries read the hourly
    -- rollup.
    PacificDays Day Day
  deriving stock (Eq, Show)

-- | A time series of average listener counts.
data Series
  = -- | Five-minute buckets in a 'Window'.
    FiveMinuteSeries UTCTime UTCTime
  | -- | Hour buckets on 'PacificDays'.
    HourlySeries Day Day
  | -- | Day buckets on 'PacificDays'. Each bucket starts at midnight Pacific.
    DailySeries Day Day
  deriving stock (Eq, Show)

-- | The snapshots that a series aggregates.
seriesSpan :: Series -> Span
seriesSpan = \case
  FiveMinuteSeries start end -> Window start end
  HourlySeries firstDay lastDay -> PacificDays firstDay lastDay
  DailySeries firstDay lastDay -> PacificDays firstDay lastDay

-- | The average listener count for one weekday and hour in station time.
data HeatmapRow = HeatmapRow
  { -- | ISO weekday, from 1 (Monday) to 7 (Sunday)
    weekday :: Int32,
    -- | Hour of the day, from 0 to 23
    hour :: Int32,
    avgListeners :: Double
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (DecodeRow)
  deriving (Display) via (RecordInstance HeatmapRow)

-- | The first instant of the first day and the first instant after the last
-- day.
pacificBounds :: Day -> Day -> (UTCTime, UTCTime)
pacificBounds firstDay lastDay =
  (startOfPacificDay firstDay, startOfPacificDay (addDays 1 lastDay))

--------------------------------------------------------------------------------
-- Inserts

-- | Insert a snapshot and add it to the rollup row of its hour.
insertSnapshot ::
  -- | The listener count
  Int32 ->
  -- | The time of the snapshot
  UTCTime ->
  Hasql.Statement () ()
insertSnapshot count recordedAt =
  interp
    True
    [sql|
      WITH snapshot AS (
        INSERT INTO listener_snapshots (listener_count, recorded_at)
        VALUES (#{count} :: int4, #{recordedAt})
        RETURNING listener_count, recorded_at
      )
      INSERT INTO listener_snapshot_hours (hour_start, listener_sum, snapshot_count, listener_max)
      SELECT date_trunc('hour', recorded_at, 'UTC'), listener_count, 1, listener_count
      FROM snapshot
      ON CONFLICT (hour_start) DO UPDATE SET
        listener_sum = listener_snapshot_hours.listener_sum + EXCLUDED.listener_sum,
        snapshot_count = listener_snapshot_hours.snapshot_count + EXCLUDED.snapshot_count,
        listener_max = GREATEST(listener_snapshot_hours.listener_max, EXCLUDED.listener_max)
    |]

--------------------------------------------------------------------------------
-- Queries

-- | Get the average listener count of each bucket in a series, ordered by
-- time.
--
-- Each bucket starts at a time in station time (@America/Los_Angeles@). A
-- bucket with no snapshots has no row.
getSnapshotBuckets :: Series -> Hasql.Statement () [(Double, UTCTime)]
getSnapshotBuckets = \case
  FiveMinuteSeries start end ->
    interp
      False
      [sql|
        SELECT AVG(listener_count)::float8,
               date_trunc('hour', recorded_at, 'America/Los_Angeles')
                 + (EXTRACT(MINUTE FROM recorded_at)::int / 5) * INTERVAL '5 minutes'
                 AS bucket
        FROM listener_snapshots
        WHERE recorded_at >= #{start} AND recorded_at < #{end}
        GROUP BY bucket
        ORDER BY bucket
      |]
  HourlySeries firstDay lastDay ->
    let (start, end) = pacificBounds firstDay lastDay
     in interp
          False
          [sql|
            SELECT (listener_sum::numeric / snapshot_count)::float8, hour_start
            FROM listener_snapshot_hours
            WHERE hour_start >= #{start} AND hour_start < #{end}
            ORDER BY hour_start
          |]
  DailySeries firstDay lastDay ->
    let (start, end) = pacificBounds firstDay lastDay
     in interp
          False
          [sql|
            SELECT (SUM(listener_sum)::numeric / SUM(snapshot_count))::float8,
                   date_trunc('day', hour_start, 'America/Los_Angeles') AS bucket
            FROM listener_snapshot_hours
            WHERE hour_start >= #{start} AND hour_start < #{end}
            GROUP BY bucket
            ORDER BY bucket
          |]

-- | Get the peak listener count in a span.
--
-- Returns 'Nothing' when the span contains no snapshots.
getPeakInRange :: Span -> Hasql.Statement () (Maybe Int64)
getPeakInRange = \case
  Window start end ->
    (getOneColumn =<<)
      <$> interp
        False
        [sql|
          SELECT MAX(listener_count)::bigint
          FROM listener_snapshots
          WHERE recorded_at >= #{start} AND recorded_at < #{end}
        |]
  PacificDays firstDay lastDay ->
    let (start, end) = pacificBounds firstDay lastDay
     in (getOneColumn =<<)
          <$> interp
            False
            [sql|
              SELECT MAX(listener_max)::bigint
              FROM listener_snapshot_hours
              WHERE hour_start >= #{start} AND hour_start < #{end}
            |]

-- | Get the average listener count for each weekday and hour in a span.
--
-- The weekday and the hour are in station time (@America/Los_Angeles@). A
-- weekday and hour with no snapshots has no row.
getHourlyHeatmap :: Span -> Hasql.Statement () [HeatmapRow]
getHourlyHeatmap = \case
  Window start end ->
    interp
      False
      [sql|
        SELECT EXTRACT(ISODOW FROM recorded_at AT TIME ZONE 'America/Los_Angeles')::int4 AS weekday,
               EXTRACT(HOUR FROM recorded_at AT TIME ZONE 'America/Los_Angeles')::int4 AS hour,
               AVG(listener_count)::float8
        FROM listener_snapshots
        WHERE recorded_at >= #{start} AND recorded_at < #{end}
        GROUP BY weekday, hour
        ORDER BY weekday, hour
      |]
  PacificDays firstDay lastDay ->
    let (start, end) = pacificBounds firstDay lastDay
     in interp
          False
          [sql|
            SELECT EXTRACT(ISODOW FROM hour_start AT TIME ZONE 'America/Los_Angeles')::int4 AS weekday,
                   EXTRACT(HOUR FROM hour_start AT TIME ZONE 'America/Los_Angeles')::int4 AS hour,
                   (SUM(listener_sum)::numeric / SUM(snapshot_count))::float8
            FROM listener_snapshot_hours
            WHERE hour_start >= #{start} AND hour_start < #{end}
            GROUP BY weekday, hour
            ORDER BY weekday, hour
          |]

-- | Get the average listener count in a span.
--
-- Returns 'Nothing' when the span contains no snapshots.
getAverageInRange :: Span -> Hasql.Statement () (Maybe Double)
getAverageInRange = \case
  Window start end ->
    (getOneColumn =<<)
      <$> interp
        False
        [sql|
          SELECT AVG(listener_count)::float8
          FROM listener_snapshots
          WHERE recorded_at >= #{start} AND recorded_at < #{end}
        |]
  PacificDays firstDay lastDay ->
    let (start, end) = pacificBounds firstDay lastDay
     in (getOneColumn =<<)
          <$> interp
            False
            [sql|
              SELECT (SUM(listener_sum)::numeric / SUM(snapshot_count))::float8
              FROM listener_snapshot_hours
              WHERE hour_start >= #{start} AND hour_start < #{end}
            |]
