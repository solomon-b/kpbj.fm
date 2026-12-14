module API.Dashboard.Shows.Slug.Blog.New.Post.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.New.Post.Route (NewShowBlogPostForm (..))
import API.Links (dashboardShowBlogLinks, rootLink)
import API.Types (DashboardShowBlogRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow, requireRight)
import App.Handler.Error (HandlerError, handleRedirectErrors, throwDatabaseError, throwHandlerFailure)
import App.Monad (AppM)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad (unless, void)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.PostStatus (BlogPostStatus (..), decodeBlogPost)
import Domain.Types.Slug (Slug)
import Domain.Types.Slug qualified as Slug
import Effects.ContentSanitization qualified as Sanitize
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowBlogTags qualified as ShowBlogTags
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Log qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + redirect response.
handler ::
  Slug ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  NewShowBlogPostForm ->
  AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
handler showSlug host@(Satisfies _ auth) form =
  handleRedirectErrors "Show blog post creation" (dashboardShowBlogLinks.newGet showSlug) $ do
    authorized <- authorizeShow host showSlug
    (postId, showModel) <- action auth.raMetadata authorized form
    let detailUrl = rootLink $ dashboardShowBlogLinks.detail (Shows.slug showModel) postId
        flash = FlashMessage Success "Blog Post Created" "Your blog post has been created successfully."
    pure $ Servant.addHeader detailUrl $ Servant.addHeader (flashCookie (Just flash)) Servant.NoContent

--------------------------------------------------------------------------------

-- | Business logic: validation, post creation, and tag creation, for a show
-- that 'authorizeShow' checked.
-- Returns the new post ID and show model needed to build the redirect URL.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  NewShowBlogPostForm ->
  ExceptT HandlerError AppM (ShowBlogPosts.Id, Shows.Model)
action userMetadata authorized form = do
  -- 1. Read the show
  let showModel = getAuthorizedShow authorized

  -- 2. Validate and create blog post
  blogPostData <-
    requireRight
      Sanitize.displayContentValidationError
      (validateNewShowBlogPost form ((.id) showModel) (UserMetadata.mUserId userMetadata))

  -- 3. Insert blog post
  postId <-
    fromRightM throwDatabaseError (execQuery (ShowBlogPosts.insertShowBlogPost blogPostData)) >>= \case
      Just pid -> pure pid
      Nothing -> throwHandlerFailure "Show blog post insert returned Nothing"

  -- 4. Create tags
  lift $ createPostTags postId form
  Log.logInfo "Successfully created show blog post" postId

  pure (postId, showModel)

-- | Validate and convert form data to blog post insert data
validateNewShowBlogPost :: NewShowBlogPostForm -> Shows.Id -> User.Id -> Either Sanitize.ContentValidationError ShowBlogPosts.Insert
validateNewShowBlogPost form showId authorId = do
  let status = fromMaybe Published $ decodeBlogPost =<< nsbpfStatus form
      slug = Slug.mkSlug (nsbpfTitle form)

      -- Sanitize user input to prevent XSS attacks
      sanitizedTitle = Sanitize.sanitizeTitle (nsbpfTitle form)
      sanitizedContent = Sanitize.sanitizeUserContent (nsbpfContent form)
      sanitizedExcerpt = Sanitize.sanitizeDescription <$> nsbpfExcerpt form

  -- Validate sanitized content lengths
  validTitle <- Sanitize.validateContentLength 200 sanitizedTitle
  validContent <- Sanitize.validateContentLength 50000 sanitizedContent

  Right $
    ShowBlogPosts.Insert
      { ShowBlogPosts.sbpiId = showId,
        ShowBlogPosts.sbpiTitle = validTitle,
        ShowBlogPosts.sbpiSlug = slug,
        ShowBlogPosts.sbpiContent = validContent,
        ShowBlogPosts.sbpiExcerpt = sanitizedExcerpt,
        ShowBlogPosts.sbpiAuthorId = authorId,
        ShowBlogPosts.sbpiStatus = status
      }

-- | Create tags for a show blog post
createPostTags ::
  ShowBlogPosts.Id ->
  NewShowBlogPostForm ->
  AppM ()
createPostTags postId form = do
  let tags = nsbpfTags form
  unless (null tags) $
    traverse_ (createOrAssociateTag postId) tags

-- | Create a new tag or associate an existing one with a post
createOrAssociateTag ::
  ShowBlogPosts.Id ->
  Text ->
  AppM ()
createOrAssociateTag postId tagName =
  execQuery (ShowBlogTags.getShowBlogTagByName tagName) >>= \case
    Right (Just existingTag) -> do
      -- If tag exists, associate it
      void $ execQuery (ShowBlogPosts.addTagToShowBlogPost postId (ShowBlogTags.sbtmId existingTag))
    _ -> do
      -- otherwise, create new tag and associate it
      tagInsertResult <- execQuery (ShowBlogTags.insertShowBlogTag (ShowBlogTags.Insert tagName))
      case tagInsertResult of
        Right (Just newTagId) -> do
          void $ execQuery (ShowBlogPosts.addTagToShowBlogPost postId newTagId)
        Right Nothing -> do
          Log.logInfo ("Tag insert returned Nothing: " <> tagName) ()
        Left dbError -> do
          Log.logInfo ("Database error creating tag: " <> Text.pack (show dbError)) ()
          pure ()
