-- | Render tests for the empty states of the dashboard pages.
--
-- Each empty state is the 'Card.EmptyState' card, so the empty lists look
-- the same.
module API.Dashboard.EmptyStatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.CurrentShow.Get.Templates (noShowsEmptyState)
import API.Dashboard.Shows.Slug.Blog.Get.Templates.Page qualified as ShowBlogList
import API.Dashboard.Shows.Slug.Episodes.Get.Templates.Page qualified as EpisodeList
import App.Dashboard.Page (Page (..))
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Domain.Types.Page (paginate)
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleShow, sampleUserMetadata)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Dashboard empty states" $ do
  it "shows a host with no show the empty state card" $
    Lucid.renderText noShowsEmptyState `shouldSatisfy` Lazy.isPrefixOf emptyStateTag

  it "shows a show with no episodes the empty state card" $
    Lucid.renderText (pageBody (EpisodeList.template sampleUserMetadata sampleShow (paginate 20 1 []) [] Nothing))
      `shouldSatisfy` Lazy.isInfixOf emptyStateTag

  it "shows a show with no blog posts the empty state card" $
    Lucid.renderText (pageBody (ShowBlogList.template sampleShow (paginate 20 1 [])))
      `shouldSatisfy` Lazy.isInfixOf emptyStateTag

--------------------------------------------------------------------------------

-- | The opening tag of the empty state card.
emptyStateTag :: Lazy.Text
emptyStateTag = Lazy.takeWhile (/= '>') (Lucid.renderText (Card.card Card.EmptyState [] mempty)) <> ">"
