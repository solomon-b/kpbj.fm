-- | Render tests for the checkbox and the radio buttons.
module Component.ChoiceSpec (spec) where

--------------------------------------------------------------------------------

import Component.Choice (Requirement (..))
import Component.Choice qualified as Choice
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Classes (unlisted)
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Choice" $ do
  describe "checkbox" $ do
    it "renders the old .fb-checkbox structure and classes" $
      render (Choice.checkbox "agree" [Lucid.name_ "agree"] "Agree" Optional Nothing)
        `shouldBe` mconcat
          [ "<div class=\"flex items-start gap-2\">",
            "<input type=\"checkbox\" id=\"agree\" class=\"mt-1 cursor-pointer disabled:cursor-default\" name=\"agree\">",
            "<label for=\"agree\" class=\"cursor-pointer text-[var(--theme-fg)]\">",
            "<span class=\"font-medium\">Agree</span>",
            "</label></div>"
          ]

    it "renders the required mark for a required checkbox" $
      render (Choice.checkbox "agree" [] "Agree" Required Nothing)
        `shouldSatisfy` Text.isInfixOf "<span class=\"font-medium\">Agree<span class=\"text-[var(--theme-error)] ml-1\">*</span></span>"

    it "renders no required mark for an optional checkbox" $
      render (Choice.checkbox "agree" [] "Agree" Optional Nothing)
        `shouldNotSatisfy` Text.isInfixOf "*"

    it "renders the description under the label text" $
      render (Choice.checkbox "agree" [] "Agree" Optional (Just "Terms"))
        `shouldSatisfy` Text.isInfixOf "</span><div class=\"text-[0.875rem] text-[var(--theme-fg-muted)] mt-1\">Terms</div></label>"

  describe "radio" $ do
    it "renders the group with the old .fb-radio-group classes" $
      render (Choice.radioGroup [Lucid.id_ "g"] "x")
        `shouldBe` "<div class=\"flex flex-col gap-2\" id=\"g\">x</div>"

    it "toggles the old .fb-radio-group--error look with an Alpine condition" $
      render (Choice.radioGroup [Choice.radioErrorWhen "bad"] "x")
        `shouldSatisfy` Text.isInfixOf "x-bind:class=\"{ &#39;p-2 -m-2 border border-[var(--theme-error)]&#39;: bad }\""

    it "renders an option with the old .fb-radio-* classes" $
      render (Choice.radioOption "c-x" [Lucid.name_ "c"] "X" (Just "The x"))
        `shouldBe` mconcat
          [ "<label for=\"c-x\" class=\"flex items-start gap-2 cursor-pointer text-[var(--theme-fg)]\">",
            "<input type=\"radio\" id=\"c-x\" class=\"mt-1 cursor-pointer disabled:cursor-default\" name=\"c\">",
            "<span class=\"font-medium\">X</span>",
            "<span class=\"text-[0.875rem] text-[var(--theme-fg-muted)] ml-6\">The x</span>",
            "</label>"
          ]

  describe "tiles" $ do
    let tile = Choice.tileOption "d-a" [Lucid.name_ "d", Lucid.value_ "a"] "SUN NOV 30" ["8:00 PM", "CURRENT"]

    it "renders a tile as a label around a radio input that is hidden from view" $ do
      render tile `shouldSatisfy` Text.isPrefixOf "<label for=\"d-a\""
      render tile `shouldSatisfy` Text.isInfixOf "<input type=\"radio\" id=\"d-a\" class=\"peer sr-only\" name=\"d\" value=\"a\">"

    it "renders the main line, then each more line" $ do
      let html = render tile
          position needle = Text.length . fst $ Text.breakOn needle html
      position "SUN NOV 30" `shouldSatisfy` (< position "8:00 PM")
      position "8:00 PM" `shouldSatisfy` (< position "CURRENT")

    it "gives the selected tile the inverse colors" $ do
      render tile `shouldSatisfy` Text.isInfixOf "peer-checked:bg-[var(--theme-bg-inverse)]"
      render tile `shouldSatisfy` Text.isInfixOf "peer-checked:text-[var(--theme-fg-inverse)]"

    it "has a 1px border and the round corners of the buttons and the cards" $ do
      render tile `shouldSatisfy` Text.isInfixOf " border "
      render tile `shouldNotSatisfy` Text.isInfixOf "border-2"
      render tile `shouldSatisfy` Text.isInfixOf " rounded "

    it "shows the focus of the keyboard on the tile" $
      render tile `shouldSatisfy` Text.isInfixOf "peer-focus-visible:outline"

    it "dims the tile of a disabled input" $
      render tile `shouldSatisfy` Text.isInfixOf "peer-disabled:opacity-50"

    it "wraps the tiles of a group" $
      render (Choice.tileGroup [] "x") `shouldBe` "<div class=\"flex flex-wrap gap-2\">x</div>"

    it "has every tile class in the safelist" $
      unlisted Choice.safelist (Choice.tileGroup [] tile) `shouldBe` []

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Text
render = LText.toStrict . Lucid.renderText
