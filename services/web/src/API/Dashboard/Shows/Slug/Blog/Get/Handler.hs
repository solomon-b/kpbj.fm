{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Blog.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.Shows.Slug.Blog.Get.Templates.Page (template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Slug (Slug)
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
  Slug ->
  Maybe Int64 ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler showSlug maybePage host@(Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Show blog list" apiLinks.rootGet $ do
    authorized <- authorizeShow host showSlug
    vd <- action authorized maybePage
    let isAppendRequest = hxRequest == IsHxRequest && vd.blvPage > 1
    if isAppendRequest
      then -- Infinite scroll: return only new rows + sentinel
        pure $ renderItemsFragment vd.blvCurrentShow vd.blvPosts vd.blvPage vd.blvHasMore
      else lift $ renderDashboardPage hxRequest mFlash auth.raMetadata (ForShow vd.blvCurrentShow) NavBlog (template vd.blvCurrentShow vd.blvPosts vd.blvPage vd.blvHasMore)

--------------------------------------------------------------------------------

-- | All data needed to render the blog list page.
data BlogListViewData = BlogListViewData
  { blvCurrentShow :: Shows.Model,
    blvPosts :: [ShowBlogPosts.Model],
    blvPage :: Int64,
    blvHasMore :: Bool
  }

-- | Business logic: load a page of the blog posts of a show that
-- 'authorizeShow' checked.
action ::
  AuthorizedShow ->
  Maybe Int64 ->
  ExceptT HandlerError AppM BlogListViewData
action authorized maybePage = do
  let showModel = getAuthorizedShow authorized
      page = fromMaybe 1 maybePage
      limit = 20 :: Limit
      offset = fromIntegral $ (page - 1) * fromIntegral limit :: Offset
  allPosts <- fetchBlogPosts showModel limit offset
  pure
    BlogListViewData
      { blvCurrentShow = showModel,
        blvPosts = take (fromIntegral limit) allPosts,
        blvPage = page,
        blvHasMore = length allPosts > fromIntegral limit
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
  -- Fetch limit + 1 to check if there are more results. Read the id through
  -- the field selector. hlint reads showModel.id as a composition with
  -- Data.Function.id, and reports a redundant id.
  Txn.statement () (ShowBlogPosts.getShowBlogPosts (Shows.id showModel) (lim + 1) off)
