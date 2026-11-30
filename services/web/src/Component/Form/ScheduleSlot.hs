-- | The form field that selects the schedule slot of an episode.
--
-- The field is a group of tiles, one for each open slot of the show. The new
-- episode form and the episode edit form use it, so the two forms send the
-- same value.
module Component.Form.ScheduleSlot
  ( SlotChoice (..),
    scheduleSlotField,
    encodeScheduleValue,
  )
where

--------------------------------------------------------------------------------

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Lucid.Form.Builder

--------------------------------------------------------------------------------

-- | The slot that the episode has when the form opens.
data SlotChoice
  = -- | A new episode. It has no slot, and the user must select one.
    SelectSlot
  | -- | An episode with no slot. The user can keep it unscheduled.
    Unscheduled
  | -- | An episode with a slot. The user can keep it, change it, or clear it.
    Scheduled ShowSchedule.UpcomingShowDate
  deriving stock (Show, Eq)

-- | The @scheduled_date@ field.
--
-- Each open slot is a tile with its date and its time. The tile of the
-- current slot says @CURRENT@. An episode that exists also gets the
-- @UNSCHEDULED@ tile, which sends an empty value.
--
-- When no slot is open and the episode has no slot, the field is disabled,
-- and the browser sends no value.
scheduleSlotField ::
  SlotChoice ->
  -- | The open slots of the show, in air order
  [ShowSchedule.UpcomingShowDate] ->
  FormBuilder
scheduleSlotField choice openSlots =
  tilesField "scheduled_date" $ do
    label "Scheduled Date"
    case (choice, openSlots) of
      (SelectSlot, []) -> do
        hint "No upcoming scheduled dates."
        disabled
        addOption "" "NO OPEN SLOT"
      (SelectSlot, _) -> do
        hint "Choose when this episode will air"
        for_ openSlots slotTile
      (Unscheduled, []) -> do
        hint "No available time slots."
        disabled
        addOptionSelectedWithDesc "" "UNSCHEDULED" currentMark
      (Unscheduled, _) -> do
        hint "Choose when this episode will air"
        for_ openSlots slotTile
        addOptionSelectedWithDesc "" "UNSCHEDULED" currentMark
      (Scheduled currentSlot, _) -> do
        hint "Choose when this episode will air"
        addOptionSelectedWithDesc
          (encodeScheduleValue currentSlot)
          (slotDateLine currentSlot)
          (Text.unlines [slotTimeLine currentSlot, currentMark])
        for_ openSlots slotTile
        addOption "" "UNSCHEDULED"
  where
    slotTile :: ShowSchedule.UpcomingShowDate -> FieldBuilder
    slotTile slot = addOptionWithDesc (encodeScheduleValue slot) (slotDateLine slot) (slotTimeLine slot)

    currentMark :: Text
    currentMark = "CURRENT"

-- | The value that a slot sends: the id of its schedule template, a bar, and
-- its air date. The handlers of the two forms parse this value.
--
-- The form does not send the air time. The handler reads the air time from
-- the template, so the form cannot ask for a time the slot does not hold.
encodeScheduleValue :: ShowSchedule.UpcomingShowDate -> Text
encodeScheduleValue slot =
  display (ShowSchedule.usdTemplateId slot) <> "|" <> Text.pack (show (ShowSchedule.usdShowDate slot))

-- | The date of a slot, such as @SUN NOV 30@.
slotDateLine :: ShowSchedule.UpcomingShowDate -> Text
slotDateLine slot =
  Text.toUpper . Text.pack $ formatTime defaultTimeLocale "%a %b %-d" (ShowSchedule.usdShowDate slot)

-- | The time of a slot in Pacific time, such as @8:00 PM - 10:00 PM PT@.
slotTimeLine :: ShowSchedule.UpcomingShowDate -> Text
slotTimeLine slot =
  timeOfDay (ShowSchedule.usdStartTime slot) <> " - " <> timeOfDay (ShowSchedule.usdEndTime slot) <> " PT"
  where
    timeOfDay :: UTCTime -> Text
    timeOfDay = Text.pack . formatTime defaultTimeLocale "%-l:%M %p" . utcToPacific
