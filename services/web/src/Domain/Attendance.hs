-- | Which hosts miss their slots.
--
-- 'Effects.Database.Tables.ShowSchedule.getPastSlots' gives the finished
-- slots, each with its outcome and its hosts. This module puts them in one
-- record for each show, and in one record for each host of each show. A slot
-- counts one time for each host of the show on its date.
--
-- The measure of a record is its last 'recentWindow' slots, not a number of
-- days. So a show that airs one time each month and a show that airs each
-- week get the same measure.
module Domain.Attendance
  ( -- * Tally
    Tally (..),
    tallySlot,

    -- * Slots
    missedSlots,
    slotsOfHost,

    -- * Records
    recentWindow,
    recentSlots,
    missRun,
    lastMissed,
    showRecords,

    -- * Hosts
    HostRecord (..),
    hostRecords,
    hasRecentMiss,
    hasMiss,

    -- * Upcoming slots
    soonWindow,
    upcomingStart,
    notStarted,
    airsSoon,
    countdown,
  )
where

--------------------------------------------------------------------------------

import Data.Foldable (find)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (LocalTime (..), NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Domain.Types.Timezone (pacificToUtc)
import Effects.Database.Tables.ShowSchedule (PastSlot (..), PastSlotHost (..), ShowMissingEpisode (..), SlotOutcome (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User

--------------------------------------------------------------------------------
-- Tally

-- | A count of slots, and how many of them were missed.
--
-- Tallies add: the tally of two sets of slots is the sum of the two tallies.
data Tally = Tally
  { tMissed :: Int,
    tTotal :: Int
  }
  deriving stock (Eq, Show)

instance Semigroup Tally where
  (<>) :: Tally -> Tally -> Tally
  Tally missed1 total1 <> Tally missed2 total2 = Tally (missed1 + missed2) (total1 + total2)

instance Monoid Tally where
  mempty :: Tally
  mempty = Tally 0 0

-- | The tally of one slot.
tallySlot :: PastSlot -> Tally
tallySlot slot = case slot.psOutcome of
  Missed -> Tally 1 1
  Aired -> Tally 0 1

--------------------------------------------------------------------------------
-- Slots

isMissed :: PastSlot -> Bool
isMissed = (== Missed) . (.psOutcome)

-- | The slots with no new episode.
missedSlots :: [PastSlot] -> [PastSlot]
missedSlots = filter isMissed

-- | The slots that a user was a host of.
slotsOfHost :: User.Id -> [PastSlot] -> [PastSlot]
slotsOfHost userId = filter (any ((== userId) . (.pshUserId)) . (.psHosts))

--------------------------------------------------------------------------------
-- Records

-- | How many slots the recent part of a record holds.
recentWindow :: Int
recentWindow = 6

-- | The last 'recentWindow' slots of a record, newest first. A short record
-- gives fewer.
recentSlots ::
  -- | The record, newest first
  NonEmpty PastSlot ->
  [PastSlot]
recentSlots = NonEmpty.take recentWindow

-- | How many slots in a row were missed, from the newest slot back.
missRun ::
  -- | The record, newest first
  NonEmpty PastSlot ->
  Int
missRun = length . NonEmpty.takeWhile isMissed

-- | The newest missed slot of a record.
lastMissed ::
  -- | The record, newest first
  NonEmpty PastSlot ->
  Maybe PastSlot
lastMissed = find isMissed

-- | One record for each key, newest slot first.
records :: (Ord k) => [(k, PastSlot)] -> Map k (NonEmpty PastSlot)
records pairs =
  -- 'Map.fromListWith' puts a later value in front of an earlier one. So the
  -- pairs go in with the oldest slot first.
  Map.fromListWith (<>) [(key, slot :| []) | (key, slot) <- sortOn ((.psStart) . snd) pairs]

-- | The record of each show.
showRecords :: [PastSlot] -> Map Shows.Id (NonEmpty PastSlot)
showRecords slots = records [(slot.psShowId, slot) | slot <- slots]

--------------------------------------------------------------------------------
-- Hosts

-- | The slots of one show that one user was a host of.
data HostRecord = HostRecord
  { hrHost :: PastSlotHost,
    -- | The slots, newest first. All of them are of one show.
    hrSlots :: NonEmpty PastSlot
  }
  deriving stock (Eq, Show)

-- | One record for each host of each show.
--
-- The record with the longest run of missed slots is first. After that, the
-- order is the count of missed slots in the recent part, then the newest
-- missed slot, then the name of the host.
--
-- A slot with two hosts is in the record of each. A host of two shows has two
-- records.
hostRecords :: [PastSlot] -> [HostRecord]
hostRecords slots =
  sortOn sortKey $
    fmap toHostRecord $
      Map.elems $
        Map.intersectionWith (,) hosts $
          records [((host.pshUserId, slot.psShowId), slot) | slot <- slots, host <- slot.psHosts]
  where
    hosts :: Map (User.Id, Shows.Id) PastSlotHost
    hosts = Map.fromList [((host.pshUserId, slot.psShowId), host) | slot <- slots, host <- slot.psHosts]

    toHostRecord :: (PastSlotHost, NonEmpty PastSlot) -> HostRecord
    toHostRecord (host, hostSlots) = HostRecord {hrHost = host, hrSlots = hostSlots}

    sortKey :: HostRecord -> (Down Int, Down Int, Down (Maybe UTCTime), Text, Text)
    sortKey record =
      ( Down (missRun record.hrSlots),
        Down (length (missedSlots (recentSlots record.hrSlots))),
        Down ((.psStart) <$> lastMissed record.hrSlots),
        Text.toLower (display record.hrHost.pshDisplayName),
        (NonEmpty.head record.hrSlots).psShowTitle
      )

-- | The host missed one or more of the last 'recentWindow' slots.
hasRecentMiss :: HostRecord -> Bool
hasRecentMiss = any isMissed . recentSlots . (.hrSlots)

-- | The host missed one or more slots.
hasMiss :: HostRecord -> Bool
hasMiss = any isMissed . (.hrSlots)

--------------------------------------------------------------------------------
-- Upcoming slots

-- | How far ahead a slot with no episode needs attention.
soonWindow :: NominalDiffTime
soonWindow = 48 * 3600

-- | The instant that an upcoming slot opens.
upcomingStart :: ShowMissingEpisode -> UTCTime
upcomingStart sme = pacificToUtc (LocalTime sme.smeShowDate sme.smeStartTime)

-- | The slots that open after the current time. The query gives each slot of
-- the current day, and some of them are open or closed.
notStarted ::
  -- | The current time
  UTCTime ->
  [ShowMissingEpisode] ->
  [ShowMissingEpisode]
notStarted now = filter ((> now) . upcomingStart)

-- | The slot opens in 'soonWindow' or less from the current time.
airsSoon ::
  -- | The current time
  UTCTime ->
  ShowMissingEpisode ->
  Bool
airsSoon now sme = upcomingStart sme <= addUTCTime soonWindow now

-- | The time until a slot opens, in words. For example "in 40 min", "in 5 h",
-- or "in 3 days". Up to 'soonWindow', the unit is the hour.
countdown ::
  -- | The current time
  UTCTime ->
  -- | The instant that the slot opens
  UTCTime ->
  Text
countdown now start
  | minutes < 60 = "in " <> display minutes <> " min"
  | remaining <= soonWindow = "in " <> display (minutes `div` 60) <> " h"
  | otherwise = "in " <> display (minutes `div` (60 * 24)) <> " days"
  where
    remaining :: NominalDiffTime
    remaining = max 0 (diffUTCTime start now)

    minutes :: Int
    minutes = floor (remaining / 60)
