-- | Render tests for the infinite scroll feed.
module Component.InfiniteScrollSpec (spec) where

--------------------------------------------------------------------------------

import Component.InfiniteScroll qualified as InfiniteScroll
import Component.Pager (Pager (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.InfiniteScroll" $ do
  describe "feed" $ do
    it "holds the output of feedItems unchanged in its container" $ do
      let inner = render (InfiniteScroll.feedItems middle items)
      render (InfiniteScroll.feed middle [Lucid.id_ "list"] items)
        `shouldSatisfy` Text.isPrefixOf ("<div id=\"list\">" <> inner <> "</div>")

    it "always has the page links for a browser without JavaScript" $ do
      let html = render (InfiniteScroll.feed onlyPage [Lucid.id_ "list"] items)
      Text.count "<noscript>" html `shouldBe` 1
      html `shouldSatisfy` Text.isInfixOf "id=\"pagination-controls\""

    it "links to the previous page and the next page" $ do
      let html = noscript (render (InfiniteScroll.feed middle [] items))
      html `shouldSatisfy` Text.isInfixOf "href=\"/list?page=1\""
      html `shouldSatisfy` Text.isInfixOf "href=\"/list?page=3\""

    it "has no link where a page does not exist" $
      noscript (render (InfiniteScroll.feed onlyPage [] items))
        `shouldSatisfy` (not . Text.isInfixOf "<a ")

  describe "feedItems" $ do
    it "ends with a sentinel that the next page replaces" $ do
      let html = render (InfiniteScroll.feedItems middle items)
      html `shouldSatisfy` Text.isPrefixOf "<p>item</p><div id=\"load-more-sentinel\""
      html `shouldSatisfy` Text.isInfixOf "hx-get=\"/list?page=3\""
      html `shouldSatisfy` Text.isInfixOf "hx-swap=\"outerHTML\""
      html `shouldSatisfy` (not . Text.isInfixOf "hx-target")

    it "ends with the end marker on the last page" $ do
      let html = render (InfiniteScroll.feedItems onlyPage items)
      html `shouldSatisfy` Text.isPrefixOf "<p>item</p><div id=\"end-of-content\""
      html `shouldSatisfy` (not . Text.isInfixOf "load-more-sentinel")

--------------------------------------------------------------------------------

items :: Lucid.Html ()
items = Lucid.p_ "item"

-- | A page with a page on each side.
middle :: Pager
middle = Pager {pagerNumber = 2, pagerPrev = Just "/list?page=1", pagerNext = Just "/list?page=3"}

-- | The one page of a short list.
onlyPage :: Pager
onlyPage = Pager {pagerNumber = 1, pagerPrev = Nothing, pagerNext = Nothing}

render :: Lucid.Html () -> Text
render = LText.toStrict . Lucid.renderText

-- | The content of the @noscript@ element.
noscript :: Text -> Text
noscript = fst . Text.breakOn "</noscript>" . snd . Text.breakOn "<noscript>"
