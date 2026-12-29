{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.StationBlog.Get.Handler (handler, action, StationBlogListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.StationBlog.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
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
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.BlogPosts qualified as BlogPosts
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the station blog list page.
data StationBlogListViewData = StationBlogListViewData
  { sbvdUserMetadata :: UserMetadata.Model,
    sbvdPage :: Page BlogPosts.Model
  }

-- | Business logic: pagination and fetch blog posts.
action ::
  UserMetadata.Model ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM StationBlogListViewData
action userMetadata maybePage = do
  -- 1. Set up pagination
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page

  -- 2. Fetch blog posts
  allPosts <- fetchBlogPosts limit offset

  pure
    StationBlogListViewData
      { sbvdUserMetadata = userMetadata,
        sbvdPage = paginate pageSize page allPosts
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Maybe PageNumber ->
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Station blog list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata maybePage
    if isAppendRequest hxRequest vd.sbvdPage.pageNumber
      then pure $ itemsFragment vd.sbvdPage
      else do
        let postsTemplate = template vd.sbvdPage
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            vd.sbvdUserMetadata
            NoShow
            NavStationBlog
            postsTemplate

fetchBlogPosts ::
  Limit ->
  Offset ->
  ExceptT HandlerError AppM [BlogPosts.Model]
fetchBlogPosts limit offset =
  fromRightM throwDatabaseError $
    execQuery (BlogPosts.getAllBlogPosts limit offset)
