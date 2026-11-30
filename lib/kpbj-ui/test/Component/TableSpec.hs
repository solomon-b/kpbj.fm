-- | Render tests for the tables.
module Component.TableSpec (spec) where

--------------------------------------------------------------------------------

import Component.Table (ColumnAlign (..), ColumnHeader (..), TableConfig (..))
import Component.Table qualified as Table
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Table" $ do
  -- The panel around a table rounds the corners. A table that is inside a
  -- card, below other content, keeps square corners at the top and the bottom.
  it "does not round its own corners" $
    filter (Text.isInfixOf "rounded") wrapperClasses `shouldBe` []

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
