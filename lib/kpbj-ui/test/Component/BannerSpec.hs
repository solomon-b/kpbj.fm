-- | Render tests for the banners.
module Component.BannerSpec (spec) where

--------------------------------------------------------------------------------

import Component.Banner (BannerType (..))
import Component.Banner qualified as Banner
import Component.Tailwind qualified as Tailwind
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Design.Tokens qualified as Tokens
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Banner" $ do
  describe "bannerContainer" $ do
    let classes = classesOf (Banner.bannerContainer mempty)

    it "floats over the page, so a banner does not move the content" $
      classes `shouldSatisfy` elem "fixed"

    it "is above a modal, so a banner from a dialog shows" $
      classes `shouldSatisfy` elem "z-[60]"

    it "lets a click through its empty space to the page below" $
      classes `shouldSatisfy` elem "pointer-events-none"

    it "holds the banners that the frame gives it" $
      render (Banner.bannerContainer (Lucid.p_ "x")) `shouldSatisfy` Text.isInfixOf "<p>x</p>"

  describe "bannerItem" $ do
    let classes = classesOf (Banner.bannerItem Success "Saved" "The item is saved.")

        html = render (Banner.bannerItem Success "Saved" "The item is saved.")
        boxTag = Text.takeWhile (/= '>') html

    it "takes clicks, so a click on it works inside the container" $
      classes `shouldSatisfy` elem "pointer-events-auto"

    it "closes on a click at any place on it" $ do
      boxTag `shouldSatisfy` Text.isInfixOf "onclick=\"this.remove()\""
      classes `shouldSatisfy` elem "cursor-pointer"

    it "has no dismiss button" $ do
      html `shouldNotSatisfy` Text.isInfixOf "<button"
      html `shouldNotSatisfy` Text.isInfixOf "×"

    it "closes from the keyboard, as a button does" $ do
      boxTag `shouldSatisfy` Text.isInfixOf "role=\"button\""
      boxTag `shouldSatisfy` Text.isInfixOf "tabindex=\"0\""
      boxTag `shouldSatisfy` Text.isInfixOf "onkeydown="

    it "has a solid background below its tint, so the page does not show through" $
      classes `shouldSatisfy` elem Tokens.bgMain

    it "has the round corners of the cards and the buttons, and clips its tint to them" $ do
      classes `shouldSatisfy` elem "rounded"
      classes `shouldSatisfy` elem "overflow-hidden"

    it "keeps the border color of its type" $
      classes `shouldSatisfy` elem Tokens.successBorder

    it "puts the tint of its type on an element inside" $
      render (Banner.bannerItem Success "Saved" "The item is saved.")
        `shouldSatisfy` Text.isInfixOf Tokens.successBg

  describe "safelist" $
    it "holds every class of a banner, because a banner can first appear in an HTMX swap" $ do
      let allClasses = Text.words . Text.replace "\"" " " . Text.replace "class=" " " $ classAttributes (Banner.bannerItem Error "T" "M")
      filter (`notElem` Tailwind.safelist) allClasses `shouldBe` []

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Text
render = LText.toStrict . Lucid.renderText

-- | The classes of the first element.
classesOf :: Lucid.Html () -> [Text]
classesOf = Text.words . Text.takeWhile (/= '"') . Text.drop 7 . snd . Text.breakOn "class=\"" . render

-- | Every @class@ attribute of the HTML, each as @class="..."@, with a space
-- between them.
classAttributes :: Lucid.Html () -> Text
classAttributes html =
  Text.unwords
    [ "class=\"" <> Text.takeWhile (/= '"') rest <> "\""
    | rest <- drop 1 (Text.splitOn "class=\"" (render html))
    ]
