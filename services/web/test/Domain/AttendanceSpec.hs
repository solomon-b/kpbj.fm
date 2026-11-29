-- | Tests for the records of missed slots.
module Domain.AttendanceSpec where

{- HLINT ignore "Monoid law, left identity" -}
{- HLINT ignore "Monoid law, right identity" -}

--------------------------------------------------------------------------------

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Time (DayOfWeek (..), LocalTime (..), TimeOfDay (..), UTCTime, addUTCTime, fromGregorian, nominalDay)
import Domain.Attendance
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.Slug (Slug (..))
import Domain.Types.Timezone (pacificToUtc)
import Effects.Database.Tables.ShowSchedule (PastSlot (..), PastSlotHost (..), ShowMissingEpisode (..), SlotOutcome (..), TemplateId (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Hedgehog (Gen, annotateShow, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Gen.DomainTypes (genDisplayName)
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------
-- Generators

-- | 14:00 Pacific on January 6, 2025.
slotStart :: UTCTime
slotStart = pacificToUtc (LocalTime (fromGregorian 2025 1 6) (TimeOfDay 14 0 0))

genTally :: Gen Tally
genTally = do
  total <- Gen.int (Range.linear 0 500)
  missed <- Gen.int (Range.linear 0 total)
  pure (Tally missed total)

-- | A pool of hosts with different ids.
genHosts :: Gen [PastSlotHost]
genHosts = do
  count <- Gen.int (Range.linear 1 6)
  traverse (\n -> PastSlotHost (User.Id (fromIntegral n)) <$> genDisplayName) [1 .. count]

-- | A slot of one of three shows, with some hosts from the pool.
genSlot :: [PastSlotHost] -> Gen PastSlot
genSlot hosts = do
  showId <- Gen.element [1, 2, 3]
  week <- Gen.integral (Range.linear 0 60)
  outcome <- Gen.element [Aired, Missed]
  slotHosts <- Gen.subsequence hosts
  pure (slotOf showId week outcome slotHosts)

-- | A slot of a show. The week is the number of weeks after 'slotStart'.
slotOf :: Integer -> Integer -> SlotOutcome -> [PastSlotHost] -> PastSlot
slotOf showId week outcome hosts =
  PastSlot
    { psTemplateId = TemplateId (fromInteger showId),
      psShowId = Shows.Id (fromInteger showId),
      psShowTitle = "Show",
      psShowSlug = Slug "test-show",
      psAirDate = fromGregorian 2025 1 6,
      psStart = start,
      psEnd = addUTCTime 7200 start,
      psOutcome = outcome,
      psHosts = hosts
    }
  where
    start :: UTCTime
    start = addUTCTime (fromInteger week * 7 * nominalDay) slotStart

genSlots :: Gen [PastSlot]
genSlots = do
  hosts <- genHosts
  Gen.list (Range.linear 0 60) (genSlot hosts)

-- | A record of one show and one host, newest first, from the outcomes with
-- the newest first.
recordOf :: Integer -> PastSlotHost -> NonEmpty SlotOutcome -> NonEmpty PastSlot
recordOf showId host outcomes =
  NonEmpty.zipWith
    (\week outcome -> slotOf showId week outcome [host])
    (NonEmpty.fromList (reverse [0 .. toInteger (length outcomes) - 1]))
    outcomes

hostOne :: PastSlotHost
hostOne = PastSlotHost (User.Id 1) (mkDisplayNameUnsafe "Host One")

hostTwo :: PastSlotHost
hostTwo = PastSlotHost (User.Id 2) (mkDisplayNameUnsafe "Host Two")

-- | An upcoming slot with no episode that opens at 14:00 Pacific on January
-- 6, 2025.
upcomingSlot :: ShowMissingEpisode
upcomingSlot =
  ShowMissingEpisode
    { smeShowId = Shows.Id 1,
      smeShowTitle = "Show",
      smeShowSlug = Slug "test-show",
      smeHostNames = "Host One",
      smeShowDate = fromGregorian 2025 1 6,
      smeDayOfWeek = Monday,
      smeStartTime = TimeOfDay 14 0 0,
      smeEndTime = TimeOfDay 16 0 0
    }

-- | The instant a number of minutes before 'slotStart'.
minutesBefore :: Integer -> UTCTime
minutesBefore minutes = addUTCTime (negate (fromInteger minutes * 60)) slotStart

--------------------------------------------------------------------------------

spec :: Spec
spec =
  describe "Domain.Attendance" $ do
    describe "Tally" $ do
      it "is associative" $ hedgehog $ do
        a <- forAll genTally
        b <- forAll genTally
        c <- forAll genTally
        (a <> b) <> c === a <> (b <> c)

      it "has mempty as its identity" $ hedgehog $ do
        a <- forAll genTally
        mempty <> a === a
        a <> mempty === a

      it "counts a missed slot as 1 of 1 and an aired slot as 0 of 1" $ do
        tallySlot (slotOf 1 0 Missed []) `shouldBe` Tally 1 1
        tallySlot (slotOf 1 0 Aired []) `shouldBe` Tally 0 1

    describe "missedSlots" $
      it "keeps the missed slots only" $
        hedgehog $ do
          slots <- forAll genSlots
          let total = foldMap tallySlot slots
              missed = total.tMissed
          foldMap tallySlot (missedSlots slots) === Tally missed missed

    describe "showRecords" $ do
      it "puts each slot in the record of its show" $ hedgehog $ do
        slots <- forAll genSlots
        let showRecordMap = showRecords slots
        foldMap (foldMap tallySlot) showRecordMap === foldMap tallySlot slots
        assert $
          and [slot.psShowId == showId | (showId, record) <- Map.toList showRecordMap, slot <- toList record]

      it "puts the newest slot of a record first" $ hedgehog $ do
        slots <- forAll genSlots
        let starts = fmap (fmap (.psStart) . toList) (Map.elems (showRecords slots))
        starts === fmap (sortOn Down) starts

    describe "recentSlots" $ do
      it "is the first slots of the record, up to the window" $ hedgehog $ do
        outcomes <- forAll (Gen.nonEmpty (Range.linear 1 20) (Gen.element [Aired, Missed]))
        let record = recordOf 1 hostOne outcomes
        recentSlots record === take recentWindow (toList record)

    describe "missRun" $ do
      it "counts the missed slots from the newest slot back" $ do
        missRun (recordOf 1 hostOne (Missed :| [Missed, Aired, Missed])) `shouldBe` 2
        missRun (recordOf 1 hostOne (Aired :| [Missed, Missed])) `shouldBe` 0
        missRun (recordOf 1 hostOne (Missed :| [])) `shouldBe` 1

    describe "lastMissed" $ do
      it "is the newest missed slot" $
        lastMissed (recordOf 1 hostOne (Aired :| [Missed, Aired, Missed]))
          `shouldBe` Just (slotOf 1 2 Missed [hostOne])

      it "is Nothing for a record with no missed slot" $
        lastMissed (recordOf 1 hostOne (Aired :| [Aired])) `shouldBe` Nothing

    describe "hostRecords" $ do
      it "counts each slot one time for each of its hosts" $ hedgehog $ do
        slots <- forAll genSlots
        foldMap (foldMap tallySlot . (.hrSlots)) (hostRecords slots)
          === foldMap (\slot -> mconcat (tallySlot slot <$ slot.psHosts)) slots

      it "gives each record the slots of one show that the host was in" $ hedgehog $ do
        slots <- forAll genSlots
        let hostRecordList = hostRecords slots
        annotateShow hostRecordList
        assert $
          and
            [ slot.psShowId == (NonEmpty.head record.hrSlots).psShowId && record.hrHost `elem` slot.psHosts
            | record <- hostRecordList,
              slot <- toList record.hrSlots
            ]

      it "puts the longest run of missed slots first" $ hedgehog $ do
        slots <- forAll genSlots
        let runs = fmap (missRun . (.hrSlots)) (hostRecords slots)
        runs === sortOn Down runs

      it "gives a host of two shows two records" $ do
        let slots = [slotOf 1 0 Missed [hostOne], slotOf 2 0 Aired [hostOne]]
        fmap (\record -> (NonEmpty.head record.hrSlots).psShowId) (hostRecords slots)
          `shouldBe` [Shows.Id 1, Shows.Id 2]

      it "puts a run of missed slots before a higher count with no run" $ do
        let run = toList (recordOf 1 hostOne (Missed :| [Aired, Aired, Aired]))
            count = toList (recordOf 2 hostTwo (Aired :| [Missed, Missed, Missed]))
        fmap (.hrHost) (hostRecords (count <> run)) `shouldBe` [hostOne, hostTwo]

    describe "hasRecentMiss" $ do
      it "is true for a miss in the window" $
        fmap hasRecentMiss (hostRecords (toList (recordOf 1 hostOne (Aired :| [Missed]))))
          `shouldBe` [True]

      it "is false for a miss before the window" $ do
        let outcomes = NonEmpty.fromList (replicate recentWindow Aired <> [Missed])
            hostRecordList = hostRecords (toList (recordOf 1 hostOne outcomes))
        fmap hasRecentMiss hostRecordList `shouldBe` [False]
        fmap hasMiss hostRecordList `shouldBe` [True]

    describe "upcoming slots" $ do
      it "opens at the Pacific date and time of the slot" $
        upcomingStart upcomingSlot `shouldBe` slotStart

      it "keeps only the slots that open after the current time" $ do
        notStarted (minutesBefore 1) [upcomingSlot] `shouldBe` [upcomingSlot]
        notStarted slotStart [upcomingSlot] `shouldBe` []

      it "airs soon up to 48 hours before it opens" $ do
        airsSoon (minutesBefore (48 * 60)) upcomingSlot `shouldBe` True
        airsSoon (minutesBefore (48 * 60 + 1)) upcomingSlot `shouldBe` False

    describe "countdown" $ do
      it "gives minutes below one hour" $
        countdown (minutesBefore 40) slotStart `shouldBe` "in 40 min"

      it "gives hours up to 48 hours" $ do
        countdown (minutesBefore 60) slotStart `shouldBe` "in 1 h"
        countdown (minutesBefore (5 * 60 + 59)) slotStart `shouldBe` "in 5 h"
        countdown (minutesBefore (48 * 60)) slotStart `shouldBe` "in 48 h"

      it "gives days after 48 hours" $
        countdown (minutesBefore (3 * 24 * 60 + 5)) slotStart `shouldBe` "in 3 days"

      it "gives 0 minutes for a slot that is open" $
        countdown slotStart (minutesBefore 10) `shouldBe` "in 0 min"
