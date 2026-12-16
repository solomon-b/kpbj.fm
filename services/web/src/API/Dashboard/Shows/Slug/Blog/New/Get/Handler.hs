{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Blog.New.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.New.Get.Templates.Page (newBlogPostForm)
import API.Links (apiLinks)
import API.Types (Routes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Auth.ShowGate (AuthorizedShow, getAuthorizedShow)
import App.Dashboard.Template (forShow, renderDashboardNarrowTemplate)
import App.Handler.Error (HandlerError, handleHtmlErrors)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Log qualified
import Lucid qualified

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Satisfies 'UserMetadata.Host RoleAuth ->
  AuthorizedShow ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) authorized mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "New blog post form" apiLinks.rootGet $ do
    vd <- action auth.raMetadata authorized
    lift $ renderDashboardNarrowTemplate hxRequest mFlash vd.bnvUserMetadata (forShow auth authorized) NavBlog $ newBlogPostForm vd.bnvShowModel

--------------------------------------------------------------------------------

-- | All data needed to render the new blog post form.
data BlogNewViewData = BlogNewViewData
  { bnvUserMetadata :: UserMetadata.Model,
    bnvShowModel :: Shows.Model
  }

-- | Business logic: build the form data for a show that the show gate
-- checked.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  ExceptT HandlerError AppM BlogNewViewData
action userMetadata authorized = do
  let showModel = getAuthorizedShow authorized
  Log.logInfo "Authorized user accessing new blog post form" showModel.id

  pure
    BlogNewViewData
      { bnvUserMetadata = userMetadata,
        bnvShowModel = showModel
      }
