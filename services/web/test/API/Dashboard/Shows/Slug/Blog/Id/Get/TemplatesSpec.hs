-- | Render tests for the show blog post detail page of the dashboard.
module API.Dashboard.Shows.Slug.Blog.Id.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Get.Templates.Page (template)
import App.Dashboard.Page (Page (..))
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleShow, sampleShowBlogPost, sampleTime, sampleUserMetadata)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Shows.Slug.Blog.Id.Get.Templates" $ do
  it "renders a detail card for the header and for the content" $
    Lazy.count detailCardTag (body sampleShowBlogPost []) `shouldBe` 2

  it "adds a detail card for the tags and for the excerpt" $ do
    let post = sampleShowBlogPost {ShowBlogPosts.excerpt = Just "A short summary."}
    Lazy.count detailCardTag (body post [sampleTag]) `shouldBe` 4

  it "shows each tag as a badge" $
    body sampleShowBlogPost [sampleTag]
      `shouldSatisfy` Lazy.isInfixOf (render (Badge.badge Badge.Compact Badge.Neutral "jazz"))

  it "has the edit and delete actions in the header card" $ do
    let html = body sampleShowBlogPost []
    html `shouldSatisfy` Lazy.isInfixOf "Edit Post"
    html `shouldSatisfy` Lazy.isInfixOf "hx-delete="
    html `shouldSatisfy` Lazy.isInfixOf "hx-confirm="

  it "says that a draft is not published" $ do
    let draft = sampleShowBlogPost {ShowBlogPosts.publishedAt = Nothing}
    body draft [] `shouldSatisfy` Lazy.isInfixOf "Not published"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | The body of the page for the post and its tags.
body :: ShowBlogPosts.Model -> [ShowBlogTags.Model] -> Lazy.Text
body post tags = render (pageBody (template sampleUserMetadata sampleShow post tags))

-- | The start of the opening tag of a detail card, up to the classes that
-- the caller adds.
detailCardTag :: Lazy.Text
detailCardTag = Lazy.dropEnd 1 (Lazy.takeWhile (/= '>') (render (Card.card Card.Detail [] mempty)))

sampleTag :: ShowBlogTags.Model
sampleTag =
  ShowBlogTags.ShowBlogTag
    { ShowBlogTags.sbtmId = ShowBlogTags.Id 1,
      ShowBlogTags.sbtmName = "jazz",
      ShowBlogTags.sbtmCreatedAt = sampleTime
    }
