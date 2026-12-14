{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Blog.Id.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Get.Templates.Page (template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Either (fromRight)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Slug (Slug)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromMaybeM, fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Slug ->
  ShowBlogPosts.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler showSlug postId host@(Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Show blog post detail" apiLinks.rootGet $ do
    authorized <- authorizeShow host showSlug
    vd <- action auth.raMetadata authorized postId
    let content = template vd.bdvUserMetadata vd.bdvShowModel vd.bdvBlogPost vd.bdvTags
    lift $ renderDashboardPage hxRequest mFlash vd.bdvUserMetadata (ForShow vd.bdvShowModel) NavBlog content

--------------------------------------------------------------------------------

-- | All data needed to render the blog post detail page.
data BlogDetailViewData = BlogDetailViewData
  { bdvUserMetadata :: UserMetadata.Model,
    bdvShowModel :: Shows.Model,
    bdvBlogPost :: ShowBlogPosts.Model,
    bdvTags :: [ShowBlogTags.Model]
  }

-- | Business logic: blog post fetch and tags fetch, for a show that
-- 'authorizeShow' checked.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  ShowBlogPosts.Id ->
  ExceptT HandlerError AppM BlogDetailViewData
action userMetadata authorized postId = do
  let showModel = getAuthorizedShow authorized

  -- 1. Fetch the blog post and verify it belongs to this show
  blogPost <- fetchBlogPostOrNotFound postId showModel

  -- 2. Fetch tags for the blog post
  tags <- fromRight [] <$> execQuery (ShowBlogPosts.getTagsForShowBlogPost blogPost.id)

  pure
    BlogDetailViewData
      { bdvUserMetadata = userMetadata,
        bdvShowModel = showModel,
        bdvBlogPost = blogPost,
        bdvTags = tags
      }

-- | Fetch blog post by ID and verify it belongs to the show
fetchBlogPostOrNotFound ::
  ShowBlogPosts.Id ->
  Shows.Model ->
  ExceptT HandlerError AppM ShowBlogPosts.Model
fetchBlogPostOrNotFound postId showModel = do
  blogPost <-
    fromMaybeM (throwNotFound "Blog post") $
      fromRightM throwDatabaseError $
        execQuery (ShowBlogPosts.getShowBlogPostById postId)
  if blogPost.showId /= showModel.id
    then throwNotFound "Blog post"
    else pure blogPost
