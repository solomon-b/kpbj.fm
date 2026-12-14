{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Delete.Handler where

--------------------------------------------------------------------------------

import App.Auth.Roles (RoleAuth, Satisfies)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow)
import App.Handler.Error (HandlerError, handleBannerErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import Component.Banner (BannerType (..), renderBanner)
import Control.Monad.Trans.Except (ExceptT)
import Data.Text (Text)
import Domain.Types.Slug (Slug)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Log qualified
import Lucid qualified
import Utils (fromMaybeM, fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + banner response.
handler ::
  Slug ->
  ShowBlogPosts.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  AppM (Lucid.Html ())
handler showSlug postId host =
  handleBannerErrors "Show blog post delete" $ do
    authorized <- authorizeShow host showSlug
    action authorized postId
    pure $ do
      Lucid.toHtmlRaw ("" :: Text)
      renderBanner Success "Blog Post Deleted" "The blog post has been deleted."

--------------------------------------------------------------------------------

-- | Business logic: delete a blog post of a show that 'authorizeShow' checked.
-- A post of another show is not found.
action ::
  AuthorizedShow ->
  ShowBlogPosts.Id ->
  ExceptT HandlerError AppM ()
action authorized postId = do
  let showModel = getAuthorizedShow authorized
  deletedId <-
    fromMaybeM (throwNotFound "Blog post") $
      fromRightM throwDatabaseError $
        execQuery (ShowBlogPosts.deleteShowBlogPost showModel.id postId)
  Log.logInfo "Blog post deleted successfully" deletedId
