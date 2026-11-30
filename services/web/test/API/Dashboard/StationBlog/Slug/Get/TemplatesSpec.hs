-- | Render tests for the station blog post detail page of the dashboard.
module API.Dashboard.StationBlog.Slug.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.StationBlog.Slug.Get.Templates.Page (renderTag)
import Component.Badge qualified as Badge
import Effects.Database.Tables.BlogTags qualified as BlogTags
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleTime)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.StationBlog.Slug.Get.Templates" $ do
  it "shows a tag as the badge of the other detail pages" $
    Lucid.renderText (renderTag sampleTag)
      `shouldBe` Lucid.renderText (Badge.badge Badge.Compact Badge.Neutral "jazz")

--------------------------------------------------------------------------------

sampleTag :: BlogTags.Model
sampleTag =
  BlogTags.BlogTag
    { BlogTags.btmId = BlogTags.Id 1,
      BlogTags.btmName = "jazz",
      BlogTags.btmCreatedAt = sampleTime
    }
