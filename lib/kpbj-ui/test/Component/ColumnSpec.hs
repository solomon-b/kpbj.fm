-- | Render tests for the content column.
module Component.ColumnSpec (spec) where

--------------------------------------------------------------------------------

import Component.Column (Width (..))
import Component.Column qualified as Column
import Component.Tailwind qualified as Tailwind
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Column" $ do
  it "adds no element around wide content" $
    Lucid.renderText (Column.column Wide (Lucid.p_ "x")) `shouldBe` "<p>x</p>"

  it "puts narrow content in a column" $ do
    let html = Lucid.renderText (Column.column Narrow (Lucid.p_ "x"))
    html `shouldSatisfy` LText.isPrefixOf "<div class=\""
    html `shouldSatisfy` LText.isSuffixOf "<p>x</p></div>"

  it "puts the narrow column in the center" $
    Column.classes Narrow `shouldSatisfy` elem "mx-auto"

  it "gives the narrow column a maximum width in rem, so it follows the text size" $
    Column.classes Narrow `shouldSatisfy` elem "max-w-6xl"

  it "has its classes in the Tailwind safelist" $
    Tailwind.safelist `shouldSatisfy` \safelist -> all (`elem` safelist) (Column.classes Narrow)
