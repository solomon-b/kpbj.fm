{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Handler (EpisodeEditViewData (..), action, fetchEpisodeContext)
import App.Handler.Combinators (unsafeAuthorizedShow)
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Time (DayOfWeek (..))
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Episodes.Number.Edit.Get.Handler" $ do
      describe "fetchEpisodeContext" $ do
        it "returns episode for valid show slug and episode number" test_fetchValidEpisode
        it "returns NotFound for missing episode" test_fetchMissingEpisode
      describe "action" $ do
        it "returns the edit form data for an episode of the show" test_actionReturnsEditFormData

--------------------------------------------------------------------------------

-- | Insert a show, schedule, episode, and user for testing.
setupFixture ::
  Shows.Insert ->
  UserMetadata.UserWithMetadataInsert ->
  TRX.Transaction (Shows.Model, Episodes.Model, User.Model, UserMetadata.Model)
setupFixture showInsert userInsert = do
  (userModel, userMetaModel) <- setupUserModels userInsert

  let scheduleInsert =
        ShowSchedule.ScheduleTemplateInsert
          { stiShowId = Shows.Id 0,
            stiDayOfWeek = Monday,
            stiWeeksOfMonth = [1, 2, 3, 4, 5],
            stiStartTime = read "10:00:00",
            stiEndTime = read "11:00:00",
            stiTimezone = "America/Los_Angeles",
            stiReplayStartTime = Nothing
          }
  (showId, templateId) <- insertTestShowWithSchedule showInsert scheduleInsert

  let episodeInsert =
        Episodes.Insert
          { eiId = showId,
            eiDescription = Just "Test episode",
            eiAudioFilePath = Nothing,
            eiAudioFileSize = Nothing,
            eiAudioMimeType = Nothing,
            eiDurationSeconds = Nothing,
            eiArtworkUrl = Nothing,
            eiScheduleTemplateId = Just templateId,
            eiAirDate = Just (read "2026-03-01"),
            eiCreatedBy = userModel.mId
          }
  -- Note: 'error' is used here because Transaction does not have MonadIO,
  -- so HUnit assertions are not available in this context.
  episodeId <-
    TRX.statement () (Episodes.insertEpisode episodeInsert)
      >>= maybe (error "setupFixture: episode insert returned Nothing") pure

  showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "setupFixture: show not found") pure
  episodeModel <- TRX.statement () (Episodes.getEpisodeById episodeId) >>= maybe (error "setupFixture: episode not found") pure

  pure (showModel, episodeModel, userModel, userMetaModel)

--------------------------------------------------------------------------------

-- | Successfully fetches episode context for a valid show/episode.
test_fetchValidEpisode :: TestDBConfig -> IO ()
test_fetchValidEpisode cfg = do
  userInsert <- mkUserInsert "valid-ep" UserMetadata.Host
  let showInsert = Shows.Insert "Valid Episode Show" "valid-episode-show" Nothing Nothing Shows.Active

  bracketAppM cfg $ do
    dbResult <- runDB (TRX.transaction TRX.ReadCommitted TRX.Write (setupFixture showInsert userInsert))
    (showModel, episodeModel, _userModel, _userMetaModel) <- expectSetupRight dbResult

    result <- runExceptT $ fetchEpisodeContext showModel episodeModel.episodeNumber

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right (episode, _tracks) ->
        Episodes.id episode `shouldBe` Episodes.id episodeModel

-- | Returns NotFound when the show has no episode with the number.
test_fetchMissingEpisode :: TestDBConfig -> IO ()
test_fetchMissingEpisode cfg = do
  userInsert <- mkUserInsert "missing-ep" UserMetadata.Host
  let showInsert = Shows.Insert "Missing Episode Show" "missing-episode-edit-show" Nothing Nothing Shows.Active

  bracketAppM cfg $ do
    dbResult <- runDB (TRX.transaction TRX.ReadCommitted TRX.Write (setupFixture showInsert userInsert))
    (showModel, _episodeModel, _userModel, _userMetaModel) <- expectSetupRight dbResult

    result <- runExceptT $ fetchEpisodeContext showModel 999

    liftIO $ case result of
      Left (NotFound _) -> pure ()
      Left err -> expectationFailure $ "Expected NotFound but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"

-- | The action returns the edit form data for an episode of the show. The
-- handler checks access with 'App.Handler.Combinators.authorizeShow' before
-- 'action' runs.
test_actionReturnsEditFormData :: TestDBConfig -> IO ()
test_actionReturnsEditFormData cfg = do
  userInsert <- mkUserInsert "edit-action-host" UserMetadata.Host
  let showInsert = Shows.Insert "Edit Action Host Show" "edit-action-host-show" Nothing Nothing Shows.Active

  bracketAppM cfg $ do
    dbResult <- runDB (TRX.transaction TRX.ReadCommitted TRX.Write (setupFixture showInsert userInsert))
    (showModel, episodeModel, _userModel, userMetaModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) episodeModel.episodeNumber

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> Shows.id (eevShowModel vd) `shouldBe` Shows.id showModel
