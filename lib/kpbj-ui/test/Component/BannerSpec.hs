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

  describe "floatItem" $ do
    let floatHtml = Banner.floatItem "Title" "Body" "/open" "/close"
        classes = classesOf floatHtml
        boxTag = Text.takeWhile (/= '>') (render floatHtml)

    it "has the Info colors" $ do
      classes `shouldSatisfy` elem Tokens.infoBorder
      render floatHtml `shouldSatisfy` Text.isInfixOf Tokens.infoBg

    it "shows the title and the body as text" $ do
      let html = render (Banner.floatItem "<b>T</b>" "<i>B</i>" "/open" "/close")
      html `shouldSatisfy` Text.isInfixOf "&lt;b&gt;T"
      html `shouldNotSatisfy` Text.isInfixOf "<b>T"

    it "cuts the body to 2 lines and breaks a long word" $ do
      let bodyClasses = classAttributes floatHtml
      bodyClasses `shouldSatisfy` Text.isInfixOf "line-clamp-2"
      bodyClasses `shouldSatisfy` Text.isInfixOf "break-words"
      bodyClasses `shouldSatisfy` Text.isInfixOf "min-w-0"

    it "links the title and the body to the open URL with a plain link" $ do
      let linkTag = Text.takeWhile (/= '>') (snd (Text.breakOn "<a " (render floatHtml)))
      linkTag `shouldSatisfy` Text.isInfixOf "href=\"/open\""
      linkTag `shouldNotSatisfy` Text.isInfixOf "hx-get"

    it "has a close button that posts to the close URL and deletes the float" $ do
      let buttonTag = Text.takeWhile (/= '>') (snd (Text.breakOn "<button" (render floatHtml)))
      buttonTag `shouldSatisfy` Text.isInfixOf "hx-post=\"/close\""
      buttonTag `shouldSatisfy` Text.isInfixOf "hx-target=\"closest [data-float]\""
      buttonTag `shouldSatisfy` Text.isInfixOf "hx-swap=\"delete\""
      buttonTag `shouldSatisfy` Text.isInfixOf "aria-label=\"Close\""

    it "gives the close button padding and a hover background" $ do
      let buttonTag = Text.takeWhile (/= '>') (snd (Text.breakOn "<button" (render floatHtml)))
          buttonClasses = Text.words (Text.takeWhile (/= '"') (snd (Text.breakOnEnd "class=\"" buttonTag)))
      buttonClasses `shouldSatisfy` elem Tokens.p2
      buttonClasses `shouldSatisfy` elem Tokens.hoverBg

    it "has the data-float attribute on the box" $
      boxTag `shouldSatisfy` Text.isInfixOf "data-float"

    it "does not close on a click on its body" $
      boxTag `shouldNotSatisfy` Text.isInfixOf "onclick"

    it "takes clicks inside the container" $
      classes `shouldSatisfy` elem "pointer-events-auto"

  describe "floatMoreLine" $ do
    it "says '2 more notifications' and links to the inbox" $ do
      let html = render (Banner.floatMoreLine 2 "/inbox")
      html `shouldSatisfy` Text.isInfixOf "2 more notifications"
      html `shouldSatisfy` Text.isInfixOf "href=\"/inbox\""

    it "says '1 more notification' for one" $ do
      let html = render (Banner.floatMoreLine 1 "/inbox")
      html `shouldSatisfy` Text.isInfixOf "1 more notification"
      html `shouldNotSatisfy` Text.isInfixOf "notifications"

  describe "floatSlot" $ do
    it "has the id notification-floats" $
      render Banner.floatSlot `shouldSatisfy` Text.isInfixOf ("id=\"" <> Banner.floatSlotId <> "\"")

    it "stays last in the column" $
      classesOf Banner.floatSlot `shouldSatisfy` elem "order-last"

  describe "safelist" $ do
    it "holds every class of a banner, because a banner can first appear in an HTMX swap" $ do
      let allClasses = Text.words . Text.replace "\"" " " . Text.replace "class=" " " $ classAttributes (Banner.bannerItem Error "T" "M")
      filter (`notElem` Tailwind.safelist) allClasses `shouldBe` []

    it "holds every class of floatItem, floatMoreLine, and floatSlot" $ do
      let html = Banner.floatItem "T" "B" "/o" "/c" <> Banner.floatMoreLine 2 "/i" <> Banner.floatSlot
          allClasses = Text.words . Text.replace "\"" " " . Text.replace "class=" " " $ classAttributes html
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
