{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Database table definition and queries for @episode_play_events@.
--
-- Stores a log of when users play archived episodes via the browser audio
-- player. Populated by POST /api/analytics/episode-play.
module Effects.Database.Tables.EpisodePlayEvents
  ( -- * Types
    TopEpisodeRow (..),
    TopShowRow (..),

    -- * Queries
    insertPlayEvent,
    getDailyPlayCounts,
    getTopEpisodes,
    getTopShows,
    getTotalPlays,
  )
where

--------------------------------------------------------------------------------

import Data.Int (Int32, Int64)
import Data.Text (Text)
import Data.Text.Display (Display, RecordInstance (..))
import Data.Time (UTCTime)
import Effects.Database.Tables.Episodes qualified as Episodes
import GHC.Generics (Generic)
import Hasql.Interpolate (DecodeRow, OneColumn (..), interp, sql)
import Hasql.Statement qualified as Hasql
import Rel8

--------------------------------------------------------------------------------
-- Types

-- | Result row from 'getTopEpisodes'.
data TopEpisodeRow = TopEpisodeRow
  { episodeId :: Int64,
    showTitle :: Text,
    showSlug :: Text,
    episodeNumber :: Int64,
    playCount :: Int64
  }
  deriving stock (Generic, Show)
  deriving anyclass (DecodeRow)
  deriving (Display) via (RecordInstance TopEpisodeRow)

-- | Result row from 'getTopShows'.
data TopShowRow = TopShowRow
  { showTitle :: Text,
    showSlug :: Text,
    playCount :: Int64
  }
  deriving stock (Generic, Show)
  deriving anyclass (DecodeRow)
  deriving (Display) via (RecordInstance TopShowRow)

--------------------------------------------------------------------------------
-- Table Definition

-- | The @episode_play_events@ table definition using rel8's higher-kinded data pattern.
data EpisodePlayEvent f = EpisodePlayEvent
  { epeId :: Column f Int64,
    epeEpisodeId :: Column f Int64,
    epePlayedAt :: Column f UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (Rel8able)

episodePlayEventsSchema :: TableSchema (EpisodePlayEvent Name)
episodePlayEventsSchema =
  TableSchema
    { name = "episode_play_events",
      columns =
        EpisodePlayEvent
          { epeId = "id",
            epeEpisodeId = "episode_id",
            epePlayedAt = "played_at"
          }
    }

--------------------------------------------------------------------------------
-- Queries

-- | Get daily play counts within a time range.
--
-- Returns (count, date_label) where date_label is the day in station time
-- (@America/Los_Angeles@), formatted as @YYYY-MM-DD@.
getDailyPlayCounts :: UTCTime -> UTCTime -> Hasql.Statement () [(Int64, Text)]
getDailyPlayCounts start end =
  interp
    False
    [sql|
    SELECT COUNT(*)::bigint, to_char(played_at AT TIME ZONE 'America/Los_Angeles', 'YYYY-MM-DD') AS day_label
    FROM episode_play_events
    WHERE played_at >= #{start} AND played_at < #{end}
    GROUP BY day_label
    ORDER BY day_label
  |]

-- | Get top N episodes by play count within a time range.
getTopEpisodes :: UTCTime -> UTCTime -> Int32 -> Hasql.Statement () [TopEpisodeRow]
getTopEpisodes start end n =
  interp
    False
    [sql|
    SELECT e.id, s.title, s.slug, e.episode_number::bigint, COUNT(*)::bigint
    FROM episode_play_events epe
    JOIN episodes e ON e.id = epe.episode_id
    JOIN shows s ON s.id = e.show_id
    WHERE epe.played_at >= #{start} AND epe.played_at < #{end}
    GROUP BY e.id, s.title, s.slug, e.episode_number
    ORDER BY COUNT(*) DESC
    LIMIT #{n}
  |]

-- | Get top N shows by the play count of their episodes within a time range.
getTopShows :: UTCTime -> UTCTime -> Int32 -> Hasql.Statement () [TopShowRow]
getTopShows start end n =
  interp
    False
    [sql|
    SELECT s.title, s.slug, COUNT(*)::bigint
    FROM episode_play_events epe
    JOIN episodes e ON e.id = epe.episode_id
    JOIN shows s ON s.id = e.show_id
    WHERE epe.played_at >= #{start} AND epe.played_at < #{end}
    GROUP BY s.id, s.title, s.slug
    ORDER BY COUNT(*) DESC, s.title
    LIMIT #{n}
  |]

-- | Get total play count within a time range.
--
-- Returns 'Nothing' if there are no play events in the range.
getTotalPlays :: UTCTime -> UTCTime -> Hasql.Statement () (Maybe Int64)
getTotalPlays start end =
  (getOneColumn =<<)
    <$> interp
      False
      [sql|
        SELECT NULLIF(COUNT(*), 0)::bigint
        FROM episode_play_events
        WHERE played_at >= #{start} AND played_at < #{end}
      |]

-- | Insert a new episode play event.
insertPlayEvent :: Episodes.Id -> Hasql.Statement () ()
insertPlayEvent (Episodes.Id episodeId) =
  run_ $
    insert
      Insert
        { into = episodePlayEventsSchema,
          rows =
            values
              [ EpisodePlayEvent
                  { epeId = unsafeDefault,
                    epeEpisodeId = lit episodeId,
                    epePlayedAt = unsafeDefault
                  }
              ],
          onConflict = Abort,
          returning = NoReturning
        }
