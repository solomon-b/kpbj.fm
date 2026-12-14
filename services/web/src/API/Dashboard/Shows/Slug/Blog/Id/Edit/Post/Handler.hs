{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Route (ShowBlogEditForm (..))
import API.Links (dashboardShowBlogLinks, rootLink)
import API.Types (DashboardShowBlogRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow, requireJust)
import App.Handler.Error (HandlerError, handleRedirectErrors, throwDatabaseError, throwHandlerFailure, throwNotFound)
import App.Monad (AppM)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad (guard, void)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Control.Monad.Trans.Maybe
import Data.Foldable (traverse_)
import Data.Text (Text)
import Domain.Types.PostStatus (BlogPostStatus (..))
import Domain.Types.Slug (Slug)
import Domain.Types.Slug qualified as Slug
import Effects.ContentSanitization qualified as Sanitize
import Effects.Database.Execute (execTransaction)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as HT
import Log qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Parse blog post status from text
parseStatus :: Text -> Maybe BlogPostStatus
parseStatus "published" = Just Published
parseStatus "draft" = Just Draft
parseStatus "deleted" = Just Deleted
parseStatus _ = Nothing

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + redirect response.
handler ::
  Slug ->
  ShowBlogPosts.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  ShowBlogEditForm ->
  AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
handler showSlug postId host editForm =
  handleRedirectErrors "Blog post update" (dashboardShowBlogLinks.editGet showSlug postId) $ do
    authorized <- authorizeShow host showSlug
    (showModel, updatedPostId) <- action authorized postId editForm
    let detailUrl = rootLink $ dashboardShowBlogLinks.detail (Shows.slug showModel) updatedPostId
        flash = FlashMessage Success "Blog Post Updated" "Your blog post has been updated successfully."
    pure $ Servant.addHeader detailUrl $ Servant.addHeader (flashCookie (Just flash)) Servant.NoContent

--------------------------------------------------------------------------------

-- | Business logic: update a post of a show that 'authorizeShow' checked, and
-- sync its tags.
-- Returns the show model and post ID needed to build the redirect URL.
action ::
  AuthorizedShow ->
  ShowBlogPosts.Id ->
  ShowBlogEditForm ->
  ExceptT HandlerError AppM (Shows.Model, ShowBlogPosts.Id)
action authorized postId editForm = do
  let showModel = getAuthorizedShow authorized

  -- 1. Fetch the blog post of this show and its tags in a transaction
  (blogPost, oldTags) <- fetchBlogPostWithTags showModel postId

  -- 2. Validate status
  parsedStatus <- requireJust "Invalid blog post status value." (parseStatus (sbefStatus editForm))

  -- 3. Build update data. Sanitize user input like the create handler does.
  let newSlug = Slug.mkSlug (sbefTitle editForm)
      updateData =
        ShowBlogPosts.Insert
          { ShowBlogPosts.sbpiId = blogPost.showId,
            ShowBlogPosts.sbpiTitle = Sanitize.sanitizeTitle (sbefTitle editForm),
            ShowBlogPosts.sbpiSlug = newSlug,
            ShowBlogPosts.sbpiContent = Sanitize.sanitizeUserContent (sbefContent editForm),
            ShowBlogPosts.sbpiExcerpt = Sanitize.sanitizeDescription <$> sbefExcerpt editForm,
            ShowBlogPosts.sbpiAuthorId = blogPost.authorId,
            ShowBlogPosts.sbpiStatus = parsedStatus
          }

  -- 4. Update blog post in a transaction
  mUpdateResult <-
    fromRightM throwDatabaseError $
      execTransaction $
        runMaybeT $ do
          void $ MaybeT $ HT.statement () (ShowBlogPosts.updateShowBlogPost blogPost.id updateData)
          lift $ traverse_ (HT.statement () . ShowBlogPosts.removeTagFromShowBlogPost blogPost.id . ShowBlogTags.sbtmId) oldTags
          lift $ updatePostTags blogPost.id editForm
          pure ()

  case mUpdateResult of
    Nothing -> throwHandlerFailure "Blog post update returned Nothing"
    Just _ -> do
      Log.logInfo "Successfully updated show blog post" blogPost.id
      pure (showModel, blogPost.id)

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

-- | Update tags for a blog post (add new ones)
updatePostTags ::
  ShowBlogPosts.Id ->
  ShowBlogEditForm ->
  HT.Transaction ()
updatePostTags postId editForm =
  traverse_ (createOrAssociateTag postId) (sbefTags editForm)

-- | Create a new tag or associate an existing one with a post
createOrAssociateTag ::
  ShowBlogPosts.Id ->
  Text ->
  HT.Transaction ()
createOrAssociateTag postId tagName =
  HT.statement () (ShowBlogTags.getShowBlogTagByName tagName) >>= \case
    Just existingTag -> do
      -- If tag exists, associate it
      HT.statement () (ShowBlogPosts.addTagToShowBlogPost postId (ShowBlogTags.sbtmId existingTag))
    Nothing -> do
      -- otherwise, create new tag and associate it
      mNewTagId <- HT.statement () (ShowBlogTags.insertShowBlogTag (ShowBlogTags.Insert tagName))
      case mNewTagId of
        Just newTagId -> HT.statement () (ShowBlogPosts.addTagToShowBlogPost postId newTagId)
        Nothing -> pure () -- Insert failed unexpectedly, skip this tag
