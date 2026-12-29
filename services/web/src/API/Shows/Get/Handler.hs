{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Shows.Get.Handler where

--------------------------------------------------------------------------------

import API.Links (apiLinks)
import API.Shows.Get.Templates.Page (itemsFragment, template)
import API.Types
import App.Common (getUserInfo, renderTemplate)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.Flash (FlashMessage)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Functor ((<&>))
import Data.Has (getter)
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Domain.Types.Cookie (Cookie (..))
import Domain.Types.Filter (Filter (..))
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.Search (Search (..))
import Domain.Types.ShowFilters (ShowFilters (..))
import Domain.Types.ShowSortBy (ShowSortBy (..))
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Hasql.Pool qualified as HSQL.Pool
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the shows list page.
data ShowsViewData = ShowsViewData
  { svStorageBackend :: StorageBackend,
    svPage :: Page Shows.Model,
    svTags :: [ShowTags.ShowTagWithCount],
    svFilters :: ShowFilters
  }

--------------------------------------------------------------------------------

handler ::
  Maybe PageNumber ->
  Maybe (Filter ShowTags.Id) ->
  Maybe (Filter Shows.Status) ->
  Maybe (Filter Search) ->
  Maybe (Filter ShowSortBy) ->
  Maybe Cookie ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage maybeTag maybeStatus maybeSearch maybeSortBy cookie mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Shows list" apiLinks.rootGet $ do
    mUserInfo <- lift $ getUserInfo cookie <&> fmap snd
    vd <- action maybePage maybeTag maybeStatus maybeSearch maybeSortBy
    if isAppendRequest hxRequest vd.svPage.pageNumber
      then pure $ itemsFragment vd.svStorageBackend vd.svPage vd.svFilters
      else lift $ renderTemplate hxRequest mFlash mUserInfo (template vd.svStorageBackend vd.svTags vd.svPage vd.svFilters)

--------------------------------------------------------------------------------

-- | Business logic: fetch the tags and one page of shows.
action ::
  Maybe PageNumber ->
  Maybe (Filter ShowTags.Id) ->
  Maybe (Filter Shows.Status) ->
  Maybe (Filter Search) ->
  Maybe (Filter ShowSortBy) ->
  ExceptT HandlerError AppM ShowsViewData
action maybePage maybeTag maybeStatus maybeSearch maybeSortBy = do
  storageBackend <- asks getter
  let page = fromMaybe 1 maybePage
      pageSize = 12 :: Limit
      (limit, offset) = pageWindow pageSize page
      filters =
        ShowFilters
          { sfTag = maybeTag >>= getFilter,
            sfStatus = maybeStatus >>= getFilter,
            sfSearch = maybeSearch >>= getFilter,
            sfSortBy = maybeSortBy >>= getFilter
          }

  allTags <- fromRightM throwDatabaseError $ execQuery ShowTags.getShowTagsWithCounts

  allShows <- fromRightM throwDatabaseError $ lift $ getShows limit offset filters

  pure
    ShowsViewData
      { svStorageBackend = storageBackend,
        svPage = paginate pageSize page allShows,
        svTags = allTags,
        svFilters = filters
      }

--------------------------------------------------------------------------------

getShows ::
  Limit ->
  Offset ->
  ShowFilters ->
  AppM (Either HSQL.Pool.UsageError [Shows.Model])
getShows limit offset filters =
  case filters.sfSearch of
    Just (Search searchTerm)
      | not (Text.null $ Text.strip searchTerm) ->
          -- If search term is provided, use search function (search has its own relevance-based sorting)
          execQuery (Shows.searchShows (Search $ Text.strip searchTerm) limit offset)
    _ ->
      -- No search term, use filter and sort logic
      execQuery (Shows.getShowsFiltered filters.sfTag filters.sfStatus (fromMaybe NameAZ filters.sfSortBy) limit offset)
