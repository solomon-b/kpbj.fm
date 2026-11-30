module API.Dashboard.StationBlog.Slug.Get.Templates.Page where

--------------------------------------------------------------------------------

import API.Links (dashboardStationBlogLinks, rootLink)
import API.Types (DashboardStationBlogRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Component.TopBar qualified as TopBar
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.PostStatus (BlogPostStatus (..))
import Effects.Database.Tables.BlogPosts qualified as BlogPosts
import Effects.Database.Tables.BlogTags qualified as BlogTags
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Markdown (markdownToPlainText, renderContent)
import Lucid qualified

-- | The button that opens the new post form.
newPostButton :: Lucid.Html ()
newPostButton =
  TopBar.action (rootLink dashboardStationBlogLinks.newGet) "New Post"

-- | Station blog post detail template
template ::
  BlogPosts.Model ->
  [BlogTags.Model] ->
  Maybe UserMetadata.Model ->
  Dashboard.Page
template post tags mAuthor = Dashboard.page (Dashboard.TopBar mempty newPostButton) $ do
  Lucid.div_ [class_ $ base [Tokens.fullWidth]] $ do
    -- Header with title
    Card.card Card.Detail [Tokens.mb6] $ do
      Lucid.div_ [class_ $ base [Tokens.mb4]] $ do
        Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] $
          Lucid.toHtml post.bpmTitle
        renderStatusBadge post.bpmStatus

      -- Metadata
      Lucid.div_ [class_ $ base ["grid", "grid-cols-2", Tokens.gap4, Tokens.textSm, Tokens.fgMuted, "mt-4", "pt-4", "border-t", Tokens.borderDefault]] $ do
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold]] "Author: "
          case mAuthor of
            Just author -> Lucid.toHtml author.mDisplayName
            Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted]] "Unknown"
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold]] "Created: "
          Lucid.toHtml $ formatDateTime post.bpmCreatedAt
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold]] "Updated: "
          Lucid.toHtml $ formatDateTime post.bpmUpdatedAt
        Lucid.div_ [] $ do
          Lucid.span_ [class_ $ base [Tokens.fontBold]] "Published: "
          case post.bpmPublishedAt of
            Just pubAt -> Lucid.toHtml $ formatDateTime pubAt
            Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted]] "Not published"

    -- Tags
    if null tags
      then mempty
      else Card.card Card.Detail [Tokens.mb6] $ do
        Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Tags"
        Lucid.div_ [class_ $ base ["flex", "flex-wrap", Tokens.gap2]] $
          mapM_ renderTag tags

    -- Excerpt
    case post.bpmExcerpt of
      Just excerpt | not (Text.null excerpt) ->
        Card.card Card.Detail [Tokens.mb6] $ do
          Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Excerpt"
          -- Blog cards show the excerpt as plain text, so the preview does too.
          Lucid.p_ [class_ $ base [Tokens.fgMuted]] $
            Lucid.toHtml (markdownToPlainText excerpt)
      _ -> mempty

    -- Content preview
    Card.card Card.Detail [] $ do
      Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] "Content"
      renderContent post.bpmContent

renderStatusBadge :: BlogPostStatus -> Lucid.Html ()
renderStatusBadge = \case
  Published -> Badge.badge Badge.Regular Badge.Success "Published"
  Draft -> Badge.badge Badge.Regular Badge.Warning "Draft"
  Deleted -> Badge.badge Badge.Regular Badge.Error "Deleted"

renderTag :: BlogTags.Model -> Lucid.Html ()
renderTag tag =
  Lucid.span_
    [class_ $ base ["px-3", "py-1", Tokens.textSm, Tokens.bgAlt, "rounded"]]
    $ Lucid.toHtml tag.btmName

formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y at %l:%M %p"
