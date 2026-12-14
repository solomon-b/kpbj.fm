{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Episodes.Number.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Get.Handler (EpisodeDetailViewData (..), action)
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
import Test.Database.Helpers (insertTestEpisode, insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Episodes.Number.Get.Handler" $ do
      describe "action" $ do
        it "returns NotFound for an episode number that the show does not have" test_notFoundForMissingEpisode
        it "returns episode detail for admin with valid episode" test_returnsEpisodeDetailForAdmin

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
            eiAirDate = Just (read "2020-01-01"),
            eiCreatedBy = userModel.mId
          }
  episodeId <- insertTestEpisode episodeInsert
  showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "setupFixture: show not found") pure
  episodeModel <- TRX.statement () (Episodes.getEpisodeById episodeId) >>= maybe (error "setupFixture: episode not found") pure
  pure (showModel, episodeModel, userModel, userMetaModel)

--------------------------------------------------------------------------------

-- | An episode number that the show does not have is not found. The handler
-- checks access with 'App.Handler.Combinators.authorizeShow' before 'action'
-- runs.
test_notFoundForMissingEpisode :: TestDBConfig -> IO ()
test_notFoundForMissingEpisode cfg = do
  userInsert <- mkUserInsert "ep-detail-missing" UserMetadata.Admin
  let showInsert = Shows.Insert "Missing Episode Show" "missing-episode-show" Nothing Nothing Shows.Active

  bracketAppM cfg $ do
    dbResult <- runDB (TRX.transaction TRX.ReadCommitted TRX.Write (setupFixture showInsert userInsert))
    (showModel, _episodeModel, _userModel, userMetaModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) (Episodes.EpisodeNumber 999)

    liftIO $ case result of
      Left (NotFound _) -> pure ()
      Left err -> expectationFailure $ "Expected NotFound but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"

-- | Admin user gets full episode detail for an episode that exists.
test_returnsEpisodeDetailForAdmin :: TestDBConfig -> IO ()
test_returnsEpisodeDetailForAdmin cfg = do
  userInsert <- mkUserInsert "ep-detail-admin" UserMetadata.Admin
  let showInsert = Shows.Insert "Admin Detail Show" "admin-detail-show" Nothing Nothing Shows.Active

  bracketAppM cfg $ do
    dbResult <- runDB (TRX.transaction TRX.ReadCommitted TRX.Write (setupFixture showInsert userInsert))
    (showModel, episodeModel, _userModel, userMetaModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) episodeModel.episodeNumber

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        Episodes.id vd.edvEpisode `shouldBe` Episodes.id episodeModel
        Shows.id vd.edvShowModel `shouldBe` Shows.id showModel
