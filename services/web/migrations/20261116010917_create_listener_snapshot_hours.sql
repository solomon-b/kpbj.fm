-- An hourly rollup of listener_snapshots for the analytics page.
--
-- Each row holds the sum, the count, and the maximum of the listener counts
-- in one hour. The averages and the peaks that the page computes from these
-- rows are exact. Pacific time is a whole number of hours from UTC, so each
-- UTC hour is exactly one hour in station time.
--
-- insertSnapshot writes the snapshot and updates its hour in one statement.

CREATE TABLE listener_snapshot_hours (
  hour_start     TIMESTAMPTZ PRIMARY KEY
                 CHECK (hour_start = date_trunc('hour', hour_start, 'UTC')),
  listener_sum   BIGINT NOT NULL CHECK (listener_sum >= 0),
  snapshot_count INTEGER NOT NULL CHECK (snapshot_count > 0),
  listener_max   INTEGER NOT NULL CHECK (listener_max >= 0)
);

COMMENT ON TABLE listener_snapshot_hours IS
  'The sum, count, and maximum of the listener snapshots in each UTC hour.';

INSERT INTO listener_snapshot_hours (hour_start, listener_sum, snapshot_count, listener_max)
SELECT date_trunc('hour', recorded_at, 'UTC'),
       SUM(listener_count),
       COUNT(*),
       MAX(listener_count)
FROM listener_snapshots
GROUP BY 1;
