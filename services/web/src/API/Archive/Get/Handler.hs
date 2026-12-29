{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Archive.Get.Handler where

--------------------------------------------------------------------------------

import API.Archive.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types (Routes (..))
import App.Common (getUserInfo, renderTemplateWithFeeds)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.FeedLink (stationFeed)
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Functor ((<&>))
import Data.Has (getter)
import Data.Maybe (fromMaybe)
import Data.Time (getCurrentTime)
import Domain.Types.Cookie (Cookie (..))
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Page (Page, pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

data ArchiveListViewData = ArchiveListViewData
  { alvdStorageBackend :: StorageBackend,
    alvdPage :: Page (Episodes.Model, Shows.Model)
  }

--------------------------------------------------------------------------------

handler ::
  Maybe PageNumber ->
  Maybe Cookie ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage cookie mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Archive list" apiLinks.rootGet $ do
    mUserInfo <- lift $ getUserInfo cookie <&> fmap snd
    let page = fromMaybe 1 maybePage
        -- Infinite scroll request = HTMX request for page > 1
        isAppendRequest = hxRequest == IsHxRequest && page > 1
    vd <- action maybePage
    if isAppendRequest
      then pure $ itemsFragment vd.alvdStorageBackend vd.alvdPage
      else lift $ renderTemplateWithFeeds hxRequest mFlash mUserInfo [stationFeed] (template vd.alvdStorageBackend vd.alvdPage)

--------------------------------------------------------------------------------

-- | Fetch a page of published episodes across all shows.
action ::
  Maybe PageNumber ->
  ExceptT HandlerError AppM ArchiveListViewData
action maybePage = do
  storageBackend <- asks getter
  currentTime <- liftIO getCurrentTime
  let page = fromMaybe 1 maybePage
      pageSize = 12 :: Limit
      (limit, offset) = pageWindow pageSize page

  allEpisodes <-
    fromRightM throwDatabaseError $
      lift (execQuery (Episodes.getPublishedEpisodesWithShows currentTime limit offset))

  pure
    ArchiveListViewData
      { alvdStorageBackend = storageBackend,
        alvdPage = paginate pageSize page allEpisodes
      }
