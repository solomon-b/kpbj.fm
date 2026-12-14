{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Handler where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Templates.Form (EpisodeEditContext (..), template)
import API.Links (dashboardShowEpisodesLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Config (Environment)
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Domains (audioUploadUrl)
import App.Handler.Combinators (AuthorizedShow, authorizeShow, getAuthorizedShow)
import App.Handler.Error (HandlerError, handleRedirectErrors, throwDatabaseError, throwNotFound, throwValidationError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Control.Monad.Trans.Maybe
import Data.Has (getter)
import Data.Has qualified as Has
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (getCurrentTime)
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Domain.Types.Slug (Slug)
import Effects.Database.Execute (execQuery, execTransaction)
import Effects.Database.Tables.EpisodeTags qualified as EpisodeTags
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as HT
import Log qualified
import Lucid qualified
import Rel8 (Result)
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Slug ->
  Episodes.EpisodeNumber ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text] (Lucid.Html ()))
handler showSlug episodeNumber host@(Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleRedirectErrors "Episode edit" (dashboardShowEpisodesLinks.list showSlug Nothing) $ do
    authorized <- authorizeShow host showSlug
    vd <- action auth.raMetadata authorized episodeNumber
    html <-
      lift $
        renderDashboardPage
          hxRequest
          mFlash
          vd.eevUserMetadata
          (ForShow vd.eevShowModel)
          NavEpisodes
          (template vd.eevEditContext)
    pure $ Servant.noHeader html

--------------------------------------------------------------------------------

-- | All data needed to render the episode edit page.
data EpisodeEditViewData = EpisodeEditViewData
  { eevEditContext :: EpisodeEditContext,
    eevUserMetadata :: UserMetadata.Model,
    eevShowModel :: Shows.Model
  }

-- | Business logic: fetch an episode of a show that 'authorizeShow' checked,
-- and build the edit context.
action ::
  UserMetadata.Model ->
  AuthorizedShow ->
  Episodes.EpisodeNumber ->
  ExceptT HandlerError AppM EpisodeEditViewData
action userMetadata authorized episodeNumber = do
  let showModel = getAuthorizedShow authorized

  -- 1. Get storage backend
  backend <- asks getter

  -- 2. Fetch the episode of this show and its tracks in a transaction
  (episode, tracks) <- fetchEpisodeContext showModel episodeNumber

  -- 3. Fetch additional data for the edit form
  Log.logInfo "Authorized user accessing episode edit form" episode.id
  currentTime <- liftIO getCurrentTime

  episodeTags <- lift $ fetchEpisodeTags episode.id
  (mTemplate, mCurrentSlot) <- lift $ fetchCurrentSlot episode
  upcomingDates <- lift $ fetchUpcomingDates showModel.id

  -- 4. Get upload URL (bypasses Cloudflare in production)
  env <- asks (Has.getter @Environment)
  let uploadUrl = audioUploadUrl env

  -- 5. Build view data
  let editContext =
        EpisodeEditContext
          { eecUploadUrl = uploadUrl,
            eecBackend = backend,
            eecCurrentTime = currentTime,
            eecShow = showModel,
            eecEpisode = episode,
            eecTracks = tracks,
            eecTags = episodeTags,
            eecTemplate = mTemplate,
            eecCurrentSlot = mCurrentSlot,
            eecUpcomingDates = upcomingDates,
            eecIsStaff = UserMetadata.isStaffOrHigher userMetadata.mUserRole
          }

  pure
    EpisodeEditViewData
      { eevEditContext = editContext,
        eevUserMetadata = userMetadata,
        eevShowModel = showModel
      }

--------------------------------------------------------------------------------
-- Inline Helpers

-- | Context returned from the initial episode fetch
type EpisodeContext = (Episodes.Model, [EpisodeTrack.Model])

-- | Fetch an episode of the show and its tracks. The query filters by the
-- show, so an episode of another show is not found.
fetchEpisodeContext ::
  Shows.Model ->
  Episodes.EpisodeNumber ->
  ExceptT HandlerError AppM EpisodeContext
fetchEpisodeContext showModel episodeNumber = do
  mResult <-
    fromRightM throwDatabaseError $
      execTransaction $
        runMaybeT $ do
          episode <- MaybeT $ HT.statement () (Episodes.getEpisodeByShowAndNumber showModel.slug episodeNumber Episodes.IncludeArchived)
          tracks <- lift $ HT.statement () (EpisodeTrack.getTracksForEpisode episode.id)
          pure (episode, tracks)
  case mResult of
    Nothing -> throwNotFound "Episode"
    -- The read includes the archived episodes so that this message can name the
    -- reason. Filtering them in the query would report "not found" instead, and
    -- staff can see the episode in the list they came from.
    Just ctx@(episode, _)
      | isJust episode.deletedAt -> throwValidationError "This episode is archived. Unarchive it before you edit it."
      | otherwise -> pure ctx

fetchEpisodeTags ::
  Episodes.Id ->
  AppM [EpisodeTags.Model]
fetchEpisodeTags episodeId =
  execQuery (Episodes.getTagsForEpisode episodeId) >>= \case
    Left err -> do
      Log.logAttention "Failed to fetch episode tags" (show err)
      pure []
    Right tags -> pure tags

-- | The episode's own template, and the slot the form renders from it.
--
-- The template comes back beside the slot because the form also needs it to
-- decide whether the episode has aired. Reading it twice would let the two
-- answers disagree.
fetchCurrentSlot ::
  Episodes.Model ->
  AppM (Maybe (ShowSchedule.ScheduleTemplate Result), Maybe ShowSchedule.UpcomingShowDate)
fetchCurrentSlot episode = case (episode.scheduleTemplateId, episode.airDate) of
  (Nothing, _) -> pure (Nothing, Nothing)
  (_, Nothing) -> pure (Nothing, Nothing)
  (Just templateId, Just airDate) ->
    execQuery (ShowSchedule.getScheduleTemplateById templateId) >>= \case
      Left err -> do
        Log.logAttention "Failed to fetch schedule template" (show err)
        pure (Nothing, Nothing)
      Right Nothing -> pure (Nothing, Nothing)
      Right (Just scheduleTemplate) ->
        pure
          ( Just scheduleTemplate,
            Just (ShowSchedule.makeUpcomingShowDateFromTemplate scheduleTemplate airDate)
          )

fetchUpcomingDates ::
  Shows.Id ->
  AppM [ShowSchedule.UpcomingShowDate]
fetchUpcomingDates showId =
  execQuery (ShowSchedule.getUpcomingUnscheduledShowDates showId 4) >>= \case
    Left err -> do
      Log.logAttention "Failed to fetch upcoming dates" (show err)
      pure []
    Right dates -> pure dates
