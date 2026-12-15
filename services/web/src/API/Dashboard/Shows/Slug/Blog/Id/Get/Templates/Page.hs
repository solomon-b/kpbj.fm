{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.Slug.Blog.Id.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Templates.BlogPostRow (renderStatusBadge)
import API.Links (dashboardShowBlogLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.TopBar qualified as TopBar
import Control.Monad (forM_, unless)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Markdown (markdownToPlainText, renderContent)
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

dashboardBlogsGetUrl :: Shows.Model -> Links.URI
dashboardBlogsGetUrl showModel = Links.linkURI $ dashboardShowBlogLinks.list showModel.slug Nothing

blogEditGetUrl :: Slug -> ShowBlogPosts.Id -> Links.URI
blogEditGetUrl showSlug postId = Links.linkURI $ dashboardShowBlogLinks.editGet showSlug postId

blogDeleteUrl :: Slug -> ShowBlogPosts.Id -> Links.URI
blogDeleteUrl showSlug postId = Links.linkURI $ dashboardShowBlogLinks.delete showSlug postId

--------------------------------------------------------------------------------

-- | The button that opens the new post form.
newPostButton :: Shows.Model -> Lucid.Html ()
newPostButton showModel =
  let newBlogUrl = Links.linkURI $ dashboardShowBlogLinks.newGet showModel.slug
   in TopBar.action [i|/#{newBlogUrl}|] "New Post"

-- | Dashboard blog post detail template
template :: UserMetadata.Model -> Shows.Model -> ShowBlogPosts.Model -> [ShowBlogTags.Model] -> Dashboard.Page
template _userMeta showModel blogPost tags = Dashboard.narrow . Dashboard.page (Dashboard.TopBar mempty (newPostButton showModel)) $ do
  -- Back button and header
  Lucid.div_ [class_ $ base [Tokens.mb6]] $ do
    let backUrl = dashboardBlogsGetUrl showModel
    Lucid.a_
      [ Lucid.href_ [i|/#{backUrl}|],
        hxGet_ [i|/#{backUrl}|],
        hxTarget_ "#main-content",
        hxPushUrl_ "true",
        class_ $ base [Tokens.fgMuted, Tokens.hoverBg, Tokens.textSm, "inline-flex", "items-center", Tokens.gap2]
      ]
      $ do
        Lucid.i_ [Lucid.class_ "fa-solid fa-arrow-left"] mempty
        "Back to Blog Posts"

  -- Header with the title, the status, and the actions
  Card.card Card.Detail [Tokens.mb6] $ do
    Lucid.div_ [class_ $ base ["flex", "items-start", "justify-between", Tokens.mb4]] $ do
      Lucid.div_ $ do
        Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] $ Lucid.toHtml blogPost.title
        renderStatusBadge blogPost.status

      -- Edit and Delete buttons
      Button.group $ do
        let editUrl = blogEditGetUrl showModel.slug blogPost.id
        Button.render (Button.defaults & Button.dashboardLink [i|/#{editUrl}|]) "Edit Post"
        let deleteUrl = blogDeleteUrl showModel.slug blogPost.id
            backUrl = dashboardBlogsGetUrl showModel
        Button.render
          ( Button.defaults
              & Button.danger
              & Button.with
                [ hxDelete_ [i|/#{deleteUrl}|],
                  hxTarget_ "#main-content",
                  hxSwap_ "innerHTML",
                  hxConfirm_ "Are you sure you want to delete this blog post?",
                  hxOnAfterRequest_ [i|if(event.detail.successful) window.location.href='/#{backUrl}'|]
                ]
          )
          "Delete"

    -- Blog post metadata grid
    Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.textSm, "mt-4", "pt-4", "border-t", Tokens.borderMuted]] $ do
      renderInfo "Published" $ case blogPost.publishedAt of
        Just publishedAt -> Lucid.toHtml (formatTime defaultTimeLocale "%B %d, %Y at %I:%M %p" publishedAt)
        Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted]] "Not published"
      renderInfo "Created" $
        Lucid.toHtml (formatTime defaultTimeLocale "%B %d, %Y" blogPost.createdAt)
      renderInfo "Last Updated" $
        Lucid.toHtml (formatTime defaultTimeLocale "%B %d, %Y at %I:%M %p" blogPost.updatedAt)

  -- Tags
  unless (null tags) $
    Card.card Card.Detail [Tokens.mb6] $ do
      renderSectionTitle "Tags"
      Lucid.div_ [class_ $ base ["flex", "flex-wrap", Tokens.gap2]] $
        mapM_ renderTag tags

  -- Excerpt section (if present)
  forM_ blogPost.excerpt $ \excerpt ->
    Card.card Card.Detail [Tokens.mb6] $ do
      renderSectionTitle "Excerpt"
      -- Blog cards show the excerpt as plain text, so the preview does too.
      Lucid.p_ [class_ $ base [Tokens.fgMuted]] $ Lucid.toHtml (markdownToPlainText excerpt)

  -- Content section
  Card.card Card.Detail [] $ do
    renderSectionTitle "Content"
    renderContent blogPost.content

--------------------------------------------------------------------------------

-- | The title of a section, as on the other detail pages.
renderSectionTitle :: Lucid.Html () -> Lucid.Html ()
renderSectionTitle = Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]]

-- | One item of the metadata grid: a muted label, then the value.
renderInfo :: Text -> Lucid.Html () -> Lucid.Html ()
renderInfo label value =
  Lucid.div_ $ do
    Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted]] (Lucid.toHtml (label <> ": "))
    value

-- | Render a tag badge
renderTag :: ShowBlogTags.Model -> Lucid.Html ()
renderTag tag = Badge.badge Badge.Compact Badge.Neutral (Lucid.toHtml tag.sbtmName)
