-- | Render tests for the new episode page of the dashboard.
module API.Dashboard.Shows.Slug.Episodes.New.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.New.Get.Templates.Form (episodeUploadForm)
import API.Links (dashboardShowEpisodesLinks, rootLink)
import API.Types (DashboardShowEpisodesRoutes (..))
import Data.Text.Lazy qualified as Lazy
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleShow, sampleSlot, sampleUserMetadata)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Shows.Slug.Episodes.New.Get.Templates" $ do
  describe "a show with open slots" $ do
    let html = page [sampleSlot 7, sampleSlot 14]

    it "shows a tile for each open slot, and no tile for no slot" $ do
      Lazy.count "type=\"radio\"" html `shouldBe` 2
      html `shouldNotSatisfy` Lazy.isInfixOf "id=\"scheduled_date-\""

    it "selects no tile at the start, because a new episode must get a slot" $
      html `shouldNotSatisfy` Lazy.isInfixOf " checked"

    it "has no select for the schedule" $
      html `shouldNotSatisfy` Lazy.isInfixOf "<select"

  describe "a show with no open slot" $ do
    let html = page []

    it "shows one disabled tile and says that no date is open" $ do
      Lazy.count "type=\"radio\"" html `shouldBe` 1
      html `shouldSatisfy` Lazy.isInfixOf "NO OPEN SLOT"
      html `shouldSatisfy` Lazy.isInfixOf " disabled=\"\""
      html `shouldSatisfy` Lazy.isInfixOf "No upcoming scheduled dates."

  describe "the same form as the episode edit page" $ do
    let html = page [sampleSlot 7]

    it "renders each section as a card" $ do
      html `shouldNotSatisfy` Lazy.isInfixOf "\"fb-section\""
      Lazy.count "<section class=\"bg-[var(--theme-bg)] rounded p-6\">" html `shouldBe` 3

    it "names the sections as the edit page does" $ do
      html `shouldSatisfy` Lazy.isInfixOf ">EPISODE DETAILS</h2>"
      html `shouldSatisfy` Lazy.isInfixOf ">MEDIA FILES</h2>"
      html `shouldSatisfy` Lazy.isInfixOf ">TRACK LISTING</h2>"

    it "goes back to the episodes list of the show on cancel" $
      html `shouldSatisfy` Lazy.isInfixOf (Lazy.fromStrict (rootLink (dashboardShowEpisodesLinks.list (Shows.slug sampleShow) Nothing)))

--------------------------------------------------------------------------------

-- | The page for 'sampleShow' with the given open slots.
page :: [ShowSchedule.UpcomingShowDate] -> Lazy.Text
page openSlots =
  Lucid.renderText (episodeUploadForm "/api/uploads/audio" sampleShow openSlots sampleUserMetadata)
