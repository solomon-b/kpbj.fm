module API.Blog.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Links (blogLinks)
import API.Types
import App.Pagination (pager)
import Component.Card.BlogPost (renderStationBlogPostCard)
import Component.InfiniteScroll qualified as InfiniteScroll
import Component.PageHeader (pageHeader)
import Component.Pager (Pager)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Time (UTCTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Tables.BlogPosts qualified as BlogPosts
import Effects.Database.Tables.BlogTags qualified as BlogTags
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified

--------------------------------------------------------------------------------

-- | A blog post with its author and its tags.
type Post = (BlogPosts.Model, UserMetadata.Model, [BlogTags.Model])

-- | Main blog posts template: a list of posts with infinite scroll.
template ::
  StorageBackend ->
  UTCTime ->
  Page Post ->
  -- | The tag filter
  Maybe Text ->
  Lucid.Html ()
template backend currentTime page maybeTag = do
  -- Blog Header
  pageHeader "BLOG"

  Lucid.section_ [Lucid.id_ "blog-posts-content-container", class_ $ base [Tokens.fullWidth]] $
    if null (pageItems page)
      then InfiniteScroll.emptyFeed "No Blog Posts Yet" "Check back soon for updates from the KPBJ community!"
      else
        InfiniteScroll.feed
          (blogPager maybeTag page)
          [Lucid.id_ "blog-posts-list", class_ $ base [Tokens.fullWidth, "space-y-8"]]
          (postCards backend currentTime page)

-- | The response to a scroll request: the post cards of one page, then the
-- sentinel or the end marker.
itemsFragment ::
  StorageBackend ->
  UTCTime ->
  Page Post ->
  -- | The tag filter
  Maybe Text ->
  Lucid.Html ()
itemsFragment backend currentTime page maybeTag =
  InfiniteScroll.feedItems (blogPager maybeTag page) (postCards backend currentTime page)

-- | The cards of the posts on the page.
postCards :: StorageBackend -> UTCTime -> Page Post -> Lucid.Html ()
postCards backend currentTime = traverse_ (renderStationBlogPostCard backend currentTime)

-- | The pager of the blog list. Each page link keeps the tag filter.
blogPager :: Maybe Text -> Page a -> Pager
blogPager maybeTag = pager (\number -> blogLinks.list (Just number) maybeTag)
