{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Blog.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Templates.BlogPostRow (renderBlogPostTableRow)
import API.Links (dashboardShowBlogLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import Component.Card qualified as Card
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    PaginationConfig (..),
    renderIndexTable,
  )
import Component.TopBar qualified as TopBar
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Blog dashboard template: the post count and the new post button for the
-- top bar, and the blog posts table.
template ::
  Maybe Shows.Model ->
  [ShowBlogPosts.Model] ->
  Int64 ->
  Bool ->
  Dashboard.Page
template selectedShow blogPosts currentPage hasMore =
  Dashboard.page
    ( Dashboard.TopBar
        (TopBar.summary [Lucid.toHtml $ show (length blogPosts) <> " posts"])
        (foldMap renderNewPostButton selectedShow)
    )
    (renderBlogSection selectedShow blogPosts currentPage hasMore)

-- | The button that opens the new post form.
renderNewPostButton :: Shows.Model -> Lucid.Html ()
renderNewPostButton showModel =
  let newBlogUrl = Links.linkURI $ dashboardShowBlogLinks.newGet showModel.slug
   in TopBar.action [i|/#{newBlogUrl}|] "New Post"

-- | Blog posts table section
renderBlogSection :: Maybe Shows.Model -> [ShowBlogPosts.Model] -> Int64 -> Bool -> Lucid.Html ()
renderBlogSection selectedShow blogPosts currentPage hasMore = do
  Card.section Card.TablePanel [] $
    case (blogPosts, selectedShow) of
      ([], _) ->
        renderEmptyState
      (_, Nothing) ->
        mempty
      (_, Just showModel) ->
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "blog-posts-table-body",
              itcHeaders =
                [ ColumnHeader "TITLE" AlignLeft,
                  ColumnHeader "PUBLISHED" AlignLeft,
                  ColumnHeader "STATUS" AlignLeft,
                  ColumnHeader "ACTIONS" AlignRight
                ],
              itcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl showModel}|] else Nothing,
              itcPaginationConfig =
                Just
                  PaginationConfig
                    { pcPrevPageUrl = if currentPage > 1 then Just [i|/#{prevPageUrl showModel}|] else Nothing,
                      pcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl showModel}|] else Nothing,
                      pcCurrentPage = currentPage
                    }
            }
          (mapM_ (renderBlogPostTableRow showModel) blogPosts)
  where
    nextPageUrl :: Shows.Model -> Links.URI
    nextPageUrl showModel = Links.linkURI $ dashboardShowBlogLinks.list showModel.slug (Just (currentPage + 1))
    prevPageUrl :: Shows.Model -> Links.URI
    prevPageUrl showModel = Links.linkURI $ dashboardShowBlogLinks.list showModel.slug (Just (currentPage - 1))

-- | Empty state when no blog posts exist
renderEmptyState :: Lucid.Html ()
renderEmptyState =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] "No blog posts yet."
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] "Share your thoughts with your audience!"
