{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Shows.Slug.Get.Handler where

--------------------------------------------------------------------------------

import API.Shows.Slug.Get.Templates.Page (itemsFragment, template)
import App.Common (getUserInfo, renderTemplate, renderTemplateWithFeeds)
import App.Handler.Error (HandlerError, handlePublicErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.FeedLink (showFeed)
import Component.Flash (FlashMessage)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Functor ((<&>))
import Data.Has (getter)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime)
import Domain.Types.Cookie (Cookie (..))
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.Slug (Slug)
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Clock (currentSystemTime)
import Effects.Database.Class (runDBTransaction)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.ShowHost qualified as ShowHost
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Hasql.Pool qualified as HSQL.Pool
import Hasql.Transaction qualified as TRX
import Lucid qualified
import Rel8 (Result)
import Utils (fromMaybeM, fromRightM)

--------------------------------------------------------------------------------

data ShowViewData = ShowViewData
  { svdStorageBackend :: StorageBackend,
    svdShowModel :: Shows.Model,
    svdEpisodes :: Page Episodes.Model,
    svdHosts :: [ShowHost.ShowHostWithUser],
    svdSchedule :: [ShowSchedule.ScheduleTemplate Result],
    svdBlogPosts :: [ShowBlogPosts.Model],
    svdTags :: [ShowTags.Model]
  }

--------------------------------------------------------------------------------

handler ::
  Slug ->
  Maybe PageNumber ->
  Maybe Cookie ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler slug maybePage cookie mFlash (foldHxReq -> hxRequest) =
  handlePublicErrors "Show detail" hxRequest renderError $ do
    mUserInfo <- lift $ getUserInfo cookie <&> fmap snd
    vd <- action slug maybePage
    if isAppendRequest hxRequest vd.svdEpisodes.pageNumber
      then pure $ itemsFragment vd.svdStorageBackend vd.svdShowModel vd.svdEpisodes
      else
        lift $
          renderTemplateWithFeeds hxRequest mFlash mUserInfo [showFeed vd.svdShowModel] $
            template
              vd.svdStorageBackend
              vd.svdShowModel
              vd.svdEpisodes
              vd.svdHosts
              vd.svdSchedule
              vd.svdTags
  where
    renderError content = do
      mUserInfo <- getUserInfo cookie <&> fmap snd
      renderTemplate hxRequest mFlash mUserInfo content

--------------------------------------------------------------------------------

-- | Business logic: fetch the show, a page of its published episodes, and its
-- related details.
action ::
  Slug ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM ShowViewData
action slug maybePage = do
  backend <- asks getter
  let page = fromMaybe 1 maybePage
      pageSize = 10 :: Limit
      (limit, offset) = pageWindow pageSize page

  sm <-
    fromMaybeM (throwNotFound "Show") $
      fromRightM throwDatabaseError $
        execQuery (Shows.getShowBySlug slug)

  now <- lift currentSystemTime
  (hosts, schedule, episodes, blogPosts, tags) <-
    fromRightM throwDatabaseError $
      lift $
        fetchShowDetails now sm limit offset
  pure
    ShowViewData
      { svdStorageBackend = backend,
        svdShowModel = sm,
        svdEpisodes = paginate pageSize page episodes,
        svdHosts = hosts,
        svdSchedule = schedule,
        svdBlogPosts = blogPosts,
        svdTags = tags
      }

fetchShowDetails ::
  UTCTime ->
  Shows.Model ->
  Limit ->
  Offset ->
  AppM (Either HSQL.Pool.UsageError ([ShowHost.ShowHostWithUser], [ShowSchedule.ScheduleTemplate Result], [Episodes.Model], [ShowBlogPosts.Model], [ShowTags.Model]))
fetchShowDetails now showModel limit offset = runDBTransaction $ do
  episodes <- TRX.statement () $ Episodes.getPublishedEpisodesForShow now showModel.id limit offset
  hosts <- TRX.statement () $ ShowHost.getShowHostsWithUsers showModel.id
  blogPosts <- TRX.statement () $ ShowBlogPosts.getPublishedShowBlogPosts showModel.id 3 0
  schedule <- TRX.statement () $ ShowSchedule.getActiveScheduleTemplatesForShow showModel.id
  tags <- TRX.statement () $ Shows.getTagsForShow showModel.id
  pure (hosts, schedule, episodes, blogPosts, tags)
