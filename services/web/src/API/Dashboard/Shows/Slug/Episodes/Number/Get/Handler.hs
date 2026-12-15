{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Episodes.Number.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Get.Templates.Page (template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardNarrowTemplate)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError, throwNotAuthorized, throwNotFound)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Either (fromRight)
import Data.Has (getter)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Slug (Slug)
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.EpisodeTags qualified as EpisodeTags
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromMaybeM, fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the episode detail page.
data EpisodeDetailViewData = EpisodeDetailViewData
  { edvUserMetadata :: UserMetadata.Model,
    edvShowModel :: Shows.Model,
    edvEpisode :: Episodes.Model,
    edvTracks :: [EpisodeTrack.Model],
    edvTags :: [EpisodeTags.Model],
    edvBackend :: StorageBackend
  }

-- | Business logic: fetch episode + show, authorization, fetch tracks/tags.
action ::
  User.Model ->
  UserMetadata.Model ->
  Slug ->
  Episodes.EpisodeNumber ->
  ExceptT HandlerError AppM EpisodeDetailViewData
action user userMetadata showSlug episodeNumber = do
  -- 1. Get storage backend
  backend <- asks getter

  -- 2. Fetch the episode. Staff and admins moderate, so they can open an
  -- archived one. For a host it is not found, as on the public page.
  episode <- fetchEpisodeOrNotFound showSlug episodeNumber (archivedFilterFor userMetadata)

  -- 3. Fetch the show
  showModel <- fetchShowOrNotFound episode.showId

  -- 4. Verify user has access to this show
  requireShowAccess user userMetadata showModel

  -- 5. Fetch tracks and tags for the episode
  tracks <- fromRight [] <$> execQuery (EpisodeTrack.getTracksForEpisode episode.id)
  tags <- fromRight [] <$> execQuery (Episodes.getTagsForEpisode episode.id)

  pure
    EpisodeDetailViewData
      { edvUserMetadata = userMetadata,
        edvShowModel = showModel,
        edvEpisode = episode,
        edvTracks = tracks,
        edvTags = tags,
        edvBackend = backend
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Slug ->
  Episodes.EpisodeNumber ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler showSlug episodeNumber (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Episode detail" apiLinks.rootGet $ do
    vd <- action auth.raUser auth.raMetadata showSlug episodeNumber
    let content = template vd.edvBackend vd.edvUserMetadata vd.edvShowModel vd.edvEpisode vd.edvTracks vd.edvTags
    lift $
      renderDashboardNarrowTemplate
        hxRequest
        mFlash
        vd.edvUserMetadata
        (ForShow vd.edvShowModel)
        NavEpisodes
        content

-- | Which episodes a role may open in the dashboard.
--
-- Archive is the moderation tool, so staff and admins can read what they
-- archived. A host gets the same answer a listener gets.
archivedFilterFor :: UserMetadata.Model -> Episodes.ArchivedFilter
archivedFilterFor userMetadata
  | UserMetadata.isStaffOrHigher userMetadata.mUserRole = Episodes.IncludeArchived
  | otherwise = Episodes.ExcludeArchived

-- | Fetch episode by show slug and episode number
fetchEpisodeOrNotFound ::
  Slug ->
  Episodes.EpisodeNumber ->
  Episodes.ArchivedFilter ->
  ExceptT HandlerError AppM Episodes.Model
fetchEpisodeOrNotFound showSlug episodeNumber archived =
  fromMaybeM (throwNotFound "Episode") $
    fromRightM throwDatabaseError $
      execQuery (Episodes.getEpisodeByShowAndNumber showSlug episodeNumber archived)

-- | Fetch show by ID
fetchShowOrNotFound ::
  Shows.Id ->
  ExceptT HandlerError AppM Shows.Model
fetchShowOrNotFound showId =
  fromMaybeM (throwNotFound "Show") $
    fromRightM throwDatabaseError $
      execQuery (Shows.getShowById showId)

-- | Verify user has access to the show (admin or assigned host)
requireShowAccess ::
  User.Model ->
  UserMetadata.Model ->
  Shows.Model ->
  ExceptT HandlerError AppM ()
requireShowAccess user userMetadata showModel =
  if UserMetadata.isAdmin userMetadata.mUserRole
    then pure ()
    else do
      userShows <- fromRight [] <$> execQuery (Shows.getShowsForUser (User.mId user))
      if any (\s -> s.id == showModel.id) userShows
        then pure ()
        else throwNotAuthorized "You don't have access to this show." (Just userMetadata.mUserRole)
