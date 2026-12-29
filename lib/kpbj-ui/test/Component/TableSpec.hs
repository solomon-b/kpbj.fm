-- | Render tests for the tables.
module Component.TableSpec (spec) where

--------------------------------------------------------------------------------

import Component.Pager (Pager (..))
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

  describe "renderIndexTable" $ do
    let rows = Lucid.tr_ (Lucid.td_ "row") :: Lucid.Html ()
        render = LText.toStrict . Lucid.renderText
        config pager =
          Table.IndexTableConfig
            { Table.itcBodyId = "body",
              Table.itcHeaders = [ColumnHeader "A" AlignLeft, ColumnHeader "B" AlignLeft],
              Table.itcPager = pager
            }
        middle = Pager {pagerNumber = 2, pagerPrev = Just "/list?page=1", pagerNext = Just "/list?page=3"}
        lastPage = Pager {pagerNumber = 3, pagerPrev = Just "/list?page=2", pagerNext = Nothing}

    it "holds the output of renderTableFragment unchanged in its body" $ do
      let inner = render (Table.renderTableFragment 2 middle rows)
      render (Table.renderIndexTable (config (Just middle)) rows)
        `shouldSatisfy` Text.isInfixOf ("<tbody id=\"body\">" <> inner <> "</tbody>")

    it "puts a sentinel row that replaces itself after the rows" $ do
      let html = render (Table.renderTableFragment 2 middle rows)
      html `shouldSatisfy` Text.isPrefixOf "<tr><td>row</td></tr><tr id=\"load-more-sentinel\""
      html `shouldSatisfy` Text.isInfixOf "hx-get=\"/list?page=3\""
      html `shouldSatisfy` Text.isInfixOf "hx-swap=\"outerHTML\""
      html `shouldSatisfy` Text.isInfixOf "colspan=\"2\""
      html `shouldSatisfy` (not . Text.isInfixOf "hx-target")

    it "puts the end row and no sentinel on the last page" $ do
      let html = render (Table.renderTableFragment 2 lastPage rows)
      html `shouldSatisfy` Text.isInfixOf "id=\"end-of-content\""
      html `shouldSatisfy` (not . Text.isInfixOf "load-more-sentinel")

    it "has the page links for a browser without JavaScript" $ do
      let html = render (Table.renderIndexTable (config (Just middle)) rows)
      Text.count "<noscript>" html `shouldBe` 1
      html `shouldSatisfy` Text.isInfixOf "href=\"/list?page=1\""
      html `shouldSatisfy` Text.isInfixOf "Page 2"

    it "has no sentinel and no page links for a table with one page" $ do
      let html = render (Table.renderIndexTable (config Nothing) rows)
      html `shouldSatisfy` (not . Text.isInfixOf "load-more-sentinel")
      html `shouldSatisfy` (not . Text.isInfixOf "<noscript>")
      html `shouldSatisfy` Text.isInfixOf "id=\"end-of-content\""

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
