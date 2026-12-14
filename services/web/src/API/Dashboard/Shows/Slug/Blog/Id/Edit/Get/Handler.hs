{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Templates.Page (editBlogPostForm)
import API.Links (apiLinks)
import API.Types (Routes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardNarrowTemplate)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad (guard)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Control.Monad.Trans.Maybe
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Slug (Slug)
import Effects.Database.Execute (execTransaction)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as HT
import Log qualified
import Lucid qualified
import Utils (fromRightM)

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
  handleHtmlErrors "Blog post edit form" apiLinks.rootGet $ do
    authorized <- authorizeShow host showSlug
    vd <- action auth.raMetadata authorized postId
    lift $ renderDashboardNarrowTemplate hxRequest mFlash vd.bevUserMetadata (ForShow vd.bevShowModel) NavBlog $ editBlogPostForm vd.bevShowModel vd.bevBlogPost vd.bevTags

--------------------------------------------------------------------------------

-- | All data needed to render the blog post edit form.
data BlogEditViewData = BlogEditViewData
  { bevUserMetadata :: UserMetadata.Model,
    bevShowModel :: Shows.Model,
    bevBlogPost :: ShowBlogPosts.Model,
    bevTags :: [ShowBlogTags.Model]
  }

-- | Business logic: fetch a post of a show that 'authorizeShow' checked,
-- with its tags.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  ShowBlogPosts.Id ->
  ExceptT HandlerError AppM BlogEditViewData
action userMetadata authorized postId = do
  let showModel = getAuthorizedShow authorized

  -- 1. Fetch the blog post of this show and its tags in a transaction
  (post, tags) <- fetchBlogPostWithTags showModel postId
  Log.logInfo "Authorized user accessing blog post edit form" post.id

  pure
    BlogEditViewData
      { bevUserMetadata = userMetadata,
        bevShowModel = showModel,
        bevBlogPost = post,
        bevTags = tags
      }

-- | Fetch a blog post and its tags. A post of another show is not found.
fetchBlogPostWithTags ::
  Shows.Model ->
  ShowBlogPosts.Id ->
  ExceptT HandlerError AppM (ShowBlogPosts.Model, [ShowBlogTags.Model])
fetchBlogPostWithTags showModel postId = do
  mResult <-
    fromRightM throwDatabaseError $
      execTransaction $
        runMaybeT $ do
          post <- MaybeT $ HT.statement () (ShowBlogPosts.getShowBlogPostById postId)
          guard (post.showId == showModel.id)
          tags <- lift $ HT.statement () (ShowBlogPosts.getTagsForShowBlogPost post.id)
          pure (post, tags)

  case mResult of
    Nothing -> throwNotFound "Blog post"
    Just result -> pure result
