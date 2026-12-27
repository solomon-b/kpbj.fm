-- | Generators for 'Notification'.
module Test.Gen.Notifications
  ( notificationGen,
  )
where

--------------------------------------------------------------------------------

import Data.Text (Text)
import Data.Time (TimeOfDay (..))
import Effects.Notifications
  ( EpisodeMissingData (..),
    HostAssignedData (..),
    Notification (..),
    StaffMessageData (..),
  )
import Hedgehog (MonadGen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Gen.DomainTypes (genSlug)
import Test.Gen.Time (genDay)

--------------------------------------------------------------------------------

-- | A notification of any kind. Each kind has the same chance.
--
-- A new constructor of 'Notification' needs a generator in this list. Nothing
-- checks this, so the round-trip property does not see a kind that is not in
-- the list.
notificationGen :: (MonadGen m) => m Notification
notificationGen =
  Gen.choice
    [ HostAssigned <$> hostAssignedGen,
      EpisodeMissing <$> episodeMissingGen,
      StaffMessage <$> staffMessageGen
    ]

hostAssignedGen :: (MonadGen m) => m HostAssignedData
hostAssignedGen =
  HostAssignedData
    <$> textGen
    <*> genSlug
    <*> Gen.maybe textGen

episodeMissingGen :: (MonadGen m) => m EpisodeMissingData
episodeMissingGen =
  EpisodeMissingData
    <$> textGen
    <*> genSlug
    <*> genDay
    <*> timeOfDayGen

staffMessageGen :: (MonadGen m) => m StaffMessageData
staffMessageGen =
  StaffMessageData
    <$> textGen
    <*> textGen
    <*> textGen

-- | Text with line breaks, quotes, and markup characters.
textGen :: (MonadGen m) => m Text
textGen =
  Gen.text
    (Range.linear 0 60)
    (Gen.frequency [(3, Gen.alphaNum), (1, Gen.element ("\n\r\t\"'<>&\\ " :: String))])

-- | A time of day with whole seconds.
timeOfDayGen :: (MonadGen m) => m TimeOfDay
timeOfDayGen =
  TimeOfDay
    <$> Gen.int (Range.linear 0 23)
    <*> Gen.int (Range.linear 0 59)
    <*> (fromIntegral <$> Gen.int (Range.linear 0 59))
