{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Blog.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Templates.BlogPostRow (renderBlogPostTableRow)
import API.Links (dashboardShowBlogLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import App.Pagination (pager)
import Component.Card qualified as Card
import Component.Pager (Pager)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    renderIndexTable,
    renderTableFragment,
  )
import Component.TopBar qualified as TopBar
import Data.String.Interpolate (i)
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Blog dashboard template: the post count and the new post button for the
-- top bar, and the blog posts table.
template ::
  Shows.Model ->
  Page ShowBlogPosts.Model ->
  Dashboard.Page
template showModel page =
  Dashboard.page
    ( Dashboard.TopBar
        (TopBar.summary [Lucid.toHtml $ show (length (pageItems page)) <> " posts"])
        (renderNewPostButton showModel)
    )
    (renderBlogSection showModel page)

-- | The response to a scroll request: the blog post rows of one page, then
-- the sentinel row or the end row.
itemsFragment :: Shows.Model -> Page ShowBlogPosts.Model -> Lucid.Html ()
itemsFragment showModel page =
  renderTableFragment
    (length blogPostsHeaders)
    (blogPostsPager showModel page)
    (blogPostRows showModel page)

-- | The button that opens the new post form.
renderNewPostButton :: Shows.Model -> Lucid.Html ()
renderNewPostButton showModel =
  let newBlogUrl = Links.linkURI $ dashboardShowBlogLinks.newGet showModel.slug
   in TopBar.action [i|/#{newBlogUrl}|] "New Post"

-- | Blog posts table section
renderBlogSection :: Shows.Model -> Page ShowBlogPosts.Model -> Lucid.Html ()
renderBlogSection showModel page = do
  Card.section Card.TablePanel [] $
    case pageItems page of
      [] ->
        renderEmptyState
      _ ->
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "blog-posts-table-body",
              itcHeaders = blogPostsHeaders,
              itcPager = Just (blogPostsPager showModel page)
            }
          (blogPostRows showModel page)

-- | The column headers of the blog posts table.
blogPostsHeaders :: [ColumnHeader]
blogPostsHeaders =
  [ ColumnHeader "TITLE" AlignLeft,
    ColumnHeader "PUBLISHED" AlignLeft,
    ColumnHeader "STATUS" AlignLeft,
    ColumnHeader "ACTIONS" AlignRight
  ]

-- | The rows of the blog posts on the page.
blogPostRows :: Shows.Model -> Page ShowBlogPosts.Model -> Lucid.Html ()
blogPostRows showModel = mapM_ (renderBlogPostTableRow showModel)

-- | The pager of the blog posts list. Each page link keeps the show.
blogPostsPager :: Shows.Model -> Page a -> Pager
blogPostsPager showModel =
  pager $ \number ->
    dashboardShowBlogLinks.list showModel.slug (Just number)

-- | Empty state when no blog posts exist
renderEmptyState :: Lucid.Html ()
renderEmptyState =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] "No blog posts yet."
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] "Share your thoughts with your audience!"
