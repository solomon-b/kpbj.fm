-- | Render tests for the tables.
module Component.TableSpec (spec) where

--------------------------------------------------------------------------------

import Component.Table (ColumnAlign (..), ColumnHeader (..), TableConfig (..))
import Component.Table qualified as Table
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Design.Tokens qualified as Tokens
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Table" $ do
  -- The panel around a table rounds the corners. A table that is inside a
  -- card, below other content, keeps square corners at the top and the bottom.
  it "does not round its own corners" $
    filter (Text.isInfixOf "rounded") wrapperClasses `shouldBe` []

  describe "groupRow" $ do
    let html = LText.toStrict (Lucid.renderText (Table.groupRow "segment-1" 5 "1:00 PM"))

    it "renders a row with the id and one cell across every column" $ do
      html `shouldSatisfy` Text.isPrefixOf "<tr id=\"segment-1\""
      html `shouldSatisfy` Text.isInfixOf "<td colspan=\"5\""
      html `shouldSatisfy` Text.isSuffixOf ">1:00 PM</td></tr>"
      Text.count "<td" html `shouldBe` 1

    it "gives the cell the alternate background and bold text" $ do
      html `shouldSatisfy` Text.isInfixOf Tokens.bgAlt
      html `shouldSatisfy` Text.isInfixOf Tokens.fontBold

  describe "compactCellClasses" $ do
    it "has the horizontal padding of a header cell, so the columns align" $
      Table.compactCellClasses `shouldSatisfy` elem Tokens.px4

    it "has half of the vertical padding of a cell in the other tables" $
      Table.compactCellClasses `shouldSatisfy` elem Tokens.py2

  describe "compactRowClasses" $
    it "has every class of a row in the other tables, so a dense row has the same line and hover" $ do
      let rowHtml = LText.toStrict (Lucid.renderText (Lucid.tr_ (Table.rowAttrs "row") mempty))
      Table.compactRowClasses `shouldSatisfy` all (`Text.isInfixOf` rowHtml)
      Table.compactRowClasses `shouldSatisfy` (not . null)

--------------------------------------------------------------------------------

-- | The classes of the element around the table.
wrapperClasses :: [Text]
wrapperClasses =
  Text.words . Text.takeWhile (/= '"') . Text.drop 7 . snd . Text.breakOn "class=\"" $
    LText.toStrict (Lucid.renderText table)
  where
    table :: Lucid.Html ()
    table =
      Table.renderTableWithBodyId
        "rows"
        TableConfig {headers = [ColumnHeader "Title" AlignLeft], wrapperClass = "overflow-x-auto", tableClass = "w-full"}
        mempty
