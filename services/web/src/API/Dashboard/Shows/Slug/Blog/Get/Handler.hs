{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Blog.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Auth.ShowGate (AuthorizedShow, getAuthorizedShow)
import App.Dashboard.Template (forShow, renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (fromMaybe)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Execute (execTransaction)
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as Txn
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Satisfies 'UserMetadata.Host RoleAuth ->
  AuthorizedShow ->
  Maybe PageNumber ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) authorized maybePage mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Show blog list" apiLinks.rootGet $ do
    vd <- action authorized maybePage
    if isAppendRequest hxRequest vd.blvPage.pageNumber
      then -- Infinite scroll: return only new rows + sentinel
        pure $ itemsFragment vd.blvCurrentShow vd.blvPage
      else lift $ renderDashboardPage hxRequest mFlash auth.raMetadata (forShow auth authorized) NavBlog (template vd.blvCurrentShow vd.blvPage)

--------------------------------------------------------------------------------

-- | All data needed to render the blog list page.
data BlogListViewData = BlogListViewData
  { blvCurrentShow :: Shows.Model,
    blvPage :: Page ShowBlogPosts.Model
  }

-- | Business logic: load a page of the blog posts of a show that
-- the show gate checked.
action ::
  AuthorizedShow ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM BlogListViewData
action authorized maybePage = do
  let showModel = getAuthorizedShow authorized
      page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page
  allPosts <- fetchBlogPosts showModel limit offset
  pure
    BlogListViewData
      { blvCurrentShow = showModel,
        blvPage = paginate pageSize page allPosts
      }

-- | Fetch blog posts for a show with pagination
fetchBlogPosts ::
  Shows.Model ->
  Limit ->
  Offset ->
  ExceptT HandlerError AppM [ShowBlogPosts.Model]
fetchBlogPosts showModel limit offset =
  fromRightM throwDatabaseError $
    execTransaction (fetchBlogData showModel limit offset)

-- | Fetch blog data for dashboard with pagination
fetchBlogData :: Shows.Model -> Limit -> Offset -> Txn.Transaction [ShowBlogPosts.Model]
fetchBlogData showModel lim off =
  -- The limit from pageWindow is one more than the page size. Read the id
  -- through the field selector. hlint reads showModel.id as a composition
  -- with Data.Function.id, and reports a redundant id.
  Txn.statement () (ShowBlogPosts.getShowBlogPosts (Shows.id showModel) lim off)
