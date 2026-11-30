-- | Render tests for the parts of the dashboard top bar.
module Component.TopBarSpec (spec) where

--------------------------------------------------------------------------------

import Component.Button qualified as Button
import Component.TopBar (Option (..))
import Component.TopBar qualified as TopBar
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Classes (classesOf)
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.TopBar" $ do
  describe "summary" $ do
    it "puts a bullet between the items" $ do
      let html = render (TopBar.summary ["Mon 8pm", "42 episodes"])
      Text.count "•" html `shouldBe` 1
      position "Mon 8pm" html `shouldSatisfy` (< position "•" html)
      position "•" html `shouldSatisfy` (< position "42 episodes" html)

    it "renders nothing for no items" $
      render (TopBar.summary []) `shouldBe` ""

  describe "filters" $ do
    it "submits on a change and on the Enter key, and swaps the page" $ do
      let html = render (TopBar.filters "/dashboard/users" "x")
      html `shouldSatisfy` Text.isInfixOf "hx-get=\"/dashboard/users\""
      html `shouldSatisfy` Text.isInfixOf "hx-trigger=\"change, submit\""
      html `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      html `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

  describe "controls" $ do
    it "gives the search field, the select, and the date field the same box classes" $ do
      let boxOf = filter (`elem` TopBar.controlClasses) . classesOf
      boxOf (TopBar.search "q" "Search..." Nothing) `shouldMatchList` TopBar.controlClasses
      boxOf (TopBar.select "role" []) `shouldMatchList` TopBar.controlClasses
      boxOf (TopBar.date "day" "Day" "2025-01-06") `shouldMatchList` TopBar.controlClasses

    it "renders the search field with its name, placeholder, and value" $ do
      let html = render (TopBar.search "q" "Search..." (Just "ana"))
      html `shouldSatisfy` Text.isInfixOf "type=\"search\""
      html `shouldSatisfy` Text.isInfixOf "name=\"q\""
      html `shouldSatisfy` Text.isInfixOf "placeholder=\"Search...\""
      html `shouldSatisfy` Text.isInfixOf "value=\"ana\""

    it "selects only the selected option" $ do
      let html = render (TopBar.select "role" [Option "" "All Roles" False, Option "Host" "Host" True])
      Text.count "selected=" html `shouldBe` 1
      html `shouldSatisfy` Text.isInfixOf "<option value=\"Host\" selected=\"selected\">Host</option>"

    it "checks the checkbox only when asked" $ do
      render (TopBar.checkbox "deleted" "Deleted only" True) `shouldSatisfy` Text.isInfixOf "checked"
      render (TopBar.checkbox "deleted" "Deleted only" False) `shouldNotSatisfy` Text.isInfixOf "checked"

    it "gives the date field a label for a screen reader" $
      render (TopBar.date "day" "Day" "2025-01-06") `shouldSatisfy` Text.isInfixOf "aria-label=\"Day\""

  describe "buttons" $ do
    it "renders the action as a small primary dashboard link" $
      render (TopBar.action "/dashboard/shows/new" "New Show")
        `shouldBe` render (Button.render (Button.defaults Button.& Button.small Button.& Button.primary Button.& Button.dashboardLink "/dashboard/shows/new") "New Show")

    it "renders the button as a small secondary dashboard link" $
      render (TopBar.button "/dashboard/timeline" "NOW")
        `shouldBe` render (Button.render (Button.defaults Button.& Button.small Button.& Button.dashboardLink "/dashboard/timeline") "NOW")

  describe "safelist" $
    it "holds every class that a part renders" $ do
      let parts =
            TopBar.summary ["a", "b"]
              <> TopBar.filters "/x" (TopBar.search "q" "p" Nothing <> TopBar.select "s" [] <> TopBar.checkbox "c" "l" True <> TopBar.date "d" "D" "v")
              <> TopBar.label "x"
      filter (`notElem` TopBar.safelist) (classesOf parts) `shouldBe` []

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Text
render = LText.toStrict . Lucid.renderText

-- | The position of the first match of the needle.
position :: Text -> Text -> Int
position needle = Text.length . fst . Text.breakOn needle
