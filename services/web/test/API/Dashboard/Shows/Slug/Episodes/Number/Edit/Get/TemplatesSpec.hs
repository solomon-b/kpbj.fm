-- | Render tests for the episode edit page of the dashboard.
module API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Templates.Form (EpisodeEditContext (..), template)
import App.Dashboard.Page (Page (..))
import Data.Text.Lazy qualified as Lazy
import Domain.Types.StorageBackend (StorageBackend (..), defaultLocalConfig)
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleEpisode, sampleShow, sampleSlot, sampleTime)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Templates" $ do
  describe "an unscheduled episode with no open slot" $ do
    let html = body Nothing []

    it "shows one disabled tile that is selected" $ do
      Lazy.count "type=\"radio\"" html `shouldBe` 1
      let tile = tagWith "id=\"scheduled_date-\"" html
      tile `shouldSatisfy` Lazy.isInfixOf " checked"
      tile `shouldSatisfy` Lazy.isInfixOf " disabled"
      html `shouldSatisfy` Lazy.isInfixOf "UNSCHEDULED"

    it "says that no time slot is open" $
      html `shouldSatisfy` Lazy.isInfixOf "No available time slots."

  describe "an unscheduled episode with open slots" $ do
    let html = body Nothing [dec7, dec14]

    it "shows a tile for each open slot and a tile for no slot" $
      Lazy.count "type=\"radio\"" html `shouldBe` 3

    it "selects the tile for no slot, and no tile is disabled" $ do
      tagWith "id=\"scheduled_date-\"" html `shouldSatisfy` Lazy.isInfixOf " checked"
      tagWith "value=\"7|2025-12-07\"" html `shouldNotSatisfy` Lazy.isInfixOf " checked"
      html `shouldNotSatisfy` Lazy.isInfixOf " disabled=\"\""

    it "shows the date and the Pacific time of a slot on its tile" $ do
      html `shouldSatisfy` Lazy.isInfixOf "SUN DEC 7"
      html `shouldSatisfy` Lazy.isInfixOf "8:00 PM - 10:00 PM PT"

  describe "a scheduled episode" $ do
    let html = body (Just dec7) [dec14]

    it "selects the tile of the current slot and marks it" $ do
      tagWith "value=\"7|2025-12-07\"" html `shouldSatisfy` Lazy.isInfixOf " checked"
      Lazy.count "CURRENT" html `shouldBe` 1

    it "offers the other open slots and the tile for no slot" $ do
      html `shouldSatisfy` Lazy.isInfixOf "value=\"7|2025-12-14\""
      tagWith "id=\"scheduled_date-\"" html `shouldNotSatisfy` Lazy.isInfixOf " checked"

  it "has no select for the schedule" $
    body (Just dec7) [dec14] `shouldNotSatisfy` Lazy.isInfixOf "<select"

  it "renders each section as a card" $ do
    let html = body (Just dec7) [dec14]
    html `shouldNotSatisfy` Lazy.isInfixOf "\"fb-section\""
    Lazy.count "<section class=\"bg-[var(--theme-bg)] rounded p-6\">" html `shouldSatisfy` (>= 3)

--------------------------------------------------------------------------------

-- | The body of the page for an episode with the given current slot and the
-- given open slots.
body :: Maybe ShowSchedule.UpcomingShowDate -> [ShowSchedule.UpcomingShowDate] -> Lazy.Text
body currentSlot openSlots =
  Lucid.renderText . pageBody . template $
    EpisodeEditContext
      { eecUploadUrl = "/api/uploads/audio",
        eecBackend = LocalStorage defaultLocalConfig,
        eecCurrentTime = sampleTime,
        eecShow = sampleShow,
        eecEpisode = sampleEpisode,
        eecTracks = [],
        eecTags = [],
        eecTemplate = Nothing,
        eecCurrentSlot = currentSlot,
        eecUpcomingDates = openSlots,
        eecIsStaff = False
      }

-- | The opening tag that holds the needle, or the empty text.
tagWith :: Lazy.Text -> Lazy.Text -> Lazy.Text
tagWith needle html =
  case Lazy.breakOn needle html of
    (_, "") -> ""
    (front, rest) -> "<" <> Lazy.takeWhileEnd (/= '<') front <> Lazy.takeWhile (/= '>') rest <> ">"

dec7 :: ShowSchedule.UpcomingShowDate
dec7 = sampleSlot 7

dec14 :: ShowSchedule.UpcomingShowDate
dec14 = sampleSlot 14
