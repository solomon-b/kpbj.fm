{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Episodes.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Get.Templates.Page (itemsFragment, template)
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
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Time (Day, getCurrentTime)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.Timezone (pacificDay)
import Effects.Database.Execute (execTransaction)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as Txn
import Lucid qualified
import Rel8 (Result)
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the episode list page.
data EpisodeListViewData = EpisodeListViewData
  { elvSelectedShow :: Shows.Model,
    elvPage :: Page Episodes.Model,
    elvSchedules :: [ShowSchedule.ScheduleTemplate Result],
    elvNextShow :: Maybe ShowSchedule.UpcomingShowDate
  }

-- | Business logic: load a page of the episodes of a show that
-- the show gate checked.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM EpisodeListViewData
action userMetadata authorized maybePage = do
  today <- pacificDay <$> liftIO getCurrentTime
  let showModel = getAuthorizedShow authorized
      page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page
  -- Staff and admins moderate, so they see the archived episodes too. A host
  -- sees the live ones only.
  (allEpisodes, schedules, nextShow) <- fetchEpisodesData today showModel (archivedFilterFor userMetadata) limit offset
  pure
    EpisodeListViewData
      { elvSelectedShow = showModel,
        elvPage = paginate pageSize page allEpisodes,
        elvSchedules = schedules,
        elvNextShow = nextShow
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Satisfies 'UserMetadata.Host RoleAuth ->
  AuthorizedShow ->
  Maybe PageNumber ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) authorized maybePage mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Episodes list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata authorized maybePage
    if isAppendRequest hxRequest vd.elvPage.pageNumber
      then -- Infinite scroll: return only new rows + sentinel
        pure $ itemsFragment auth.raMetadata vd.elvSelectedShow vd.elvPage
      else do
        -- Full page: render with table, sentinel, and noscript pagination
        let content = template auth.raMetadata vd.elvSelectedShow vd.elvPage vd.elvSchedules vd.elvNextShow
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            auth.raMetadata
            (forShow auth authorized)
            NavEpisodes
            content

-- | Which episodes a role may see in the dashboard.
--
-- Archive is the moderation tool, so staff and admins see what they archived.
-- A host sees the live episodes only.
archivedFilterFor :: UserMetadata.Model -> Episodes.ArchivedFilter
archivedFilterFor userMetadata
  | UserMetadata.isStaffOrHigher userMetadata.mUserRole = Episodes.IncludeArchived
  | otherwise = Episodes.ExcludeArchived

-- | Fetch episodes data for a show with pagination
fetchEpisodesData ::
  Day ->
  Shows.Model ->
  Episodes.ArchivedFilter ->
  Limit ->
  Offset ->
  ExceptT HandlerError AppM ([Episodes.Model], [ShowSchedule.ScheduleTemplate Result], Maybe ShowSchedule.UpcomingShowDate)
fetchEpisodesData today showModel archived limit offset =
  fromRightM throwDatabaseError $
    execTransaction (fetchEpisodesDataPaginated today showModel archived limit offset)

-- | Fetch episodes data for dashboard with pagination
fetchEpisodesDataPaginated :: Day -> Shows.Model -> Episodes.ArchivedFilter -> Limit -> Offset -> Txn.Transaction ([Episodes.Model], [ShowSchedule.ScheduleTemplate Result], Maybe ShowSchedule.UpcomingShowDate)
fetchEpisodesDataPaginated date showModel archived lim off = do
  -- Read the id through the field selector. hlint reads showModel.id as a
  -- composition with Data.Function.id, and reports a redundant id.
  let showId = Shows.id showModel
  -- The limit from pageWindow is one more than the page size.
  episodes <- Txn.statement () (Episodes.getEpisodesForShow showId archived lim off)
  schedules <- Txn.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
  upcomingShows <- Txn.statement () (ShowSchedule.getUpcomingShowDates showId date 1)
  let nextShow = listToMaybe upcomingShows
  pure (episodes, schedules, nextShow)
