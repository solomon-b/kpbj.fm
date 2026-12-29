{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Episodes.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Get.Handler (EpisodeListViewData (..), action)
import App.Auth.ShowGate (unsafeAuthorizedShow)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Time (DayOfWeek (..))
import Domain.Types.Page (Page (..))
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
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

--------------------------------------------------------------------------------

-- | The handler checks access to the show with
-- 'App.Auth.ShowGate.ShowGate' before 'action' runs.
-- "App.Auth.GateSpec" tests that check.
spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Episodes.Get.Handler" $ do
      describe "action" $ do
        it "returns empty episode list for valid show with no episodes" test_emptyDbReturnsNoEpisodes
        it "inserted episode appears in episode list" test_insertedEpisodeAppears

--------------------------------------------------------------------------------
--------------------------------------------------------------------------------

-- | Admin user with a valid show slug but no episodes yields an empty list.
test_emptyDbReturnsNoEpisodes :: TestDBConfig -> IO ()
test_emptyDbReturnsNoEpisodes cfg = do
  userInsert <- mkUserInsert "ep-list-empty" UserMetadata.Admin
  let showInsert = Shows.Insert "Empty Episode Show" "empty-episode-show" Nothing Nothing Shows.Active
      scheduleInsert =
        ShowSchedule.ScheduleTemplateInsert
          { stiShowId = Shows.Id 0,
            stiDayOfWeek = Monday,
            stiWeeksOfMonth = [1, 2, 3, 4, 5],
            stiStartTime = read "10:00:00",
            stiEndTime = read "11:00:00",
            stiTimezone = "America/Los_Angeles",
            stiReplayStartTime = Nothing
          }

  bracketAppM cfg $ do
    dbResult <- runDB $
      TRX.transaction TRX.ReadCommitted TRX.Write $ do
        (_userModel, userMetaModel) <- setupUserModels userInsert
        (showId, _templateId) <- insertTestShowWithSchedule showInsert scheduleInsert
        showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
        pure (userMetaModel, showModel)
    (userMetaModel, showModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) Nothing

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        Shows.id (elvSelectedShow vd) `shouldBe` Shows.id showModel
        pageItems (elvPage vd) `shouldBe` []

-- | An episode inserted for a show appears in the list returned by action.
test_insertedEpisodeAppears :: TestDBConfig -> IO ()
test_insertedEpisodeAppears cfg = do
  userInsert <- mkUserInsert "ep-list-insert" UserMetadata.Admin
  let showInsert = Shows.Insert "Episode Insert Show" "episode-insert-show" Nothing Nothing Shows.Active
      scheduleInsert =
        ShowSchedule.ScheduleTemplateInsert
          { stiShowId = Shows.Id 0,
            stiDayOfWeek = Monday,
            stiWeeksOfMonth = [1, 2, 3, 4, 5],
            stiStartTime = read "10:00:00",
            stiEndTime = read "11:00:00",
            stiTimezone = "America/Los_Angeles",
            stiReplayStartTime = Nothing
          }

  bracketAppM cfg $ do
    dbResult <- runDB $
      TRX.transaction TRX.ReadCommitted TRX.Write $ do
        (userModel, userMetaModel) <- setupUserModels userInsert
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
        episodeModel <- TRX.statement () (Episodes.getEpisodeById episodeId) >>= maybe (error "episode not found after insert") pure
        showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
        pure (episodeModel, userMetaModel, showModel)
    (episodeModel, userMetaModel, showModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) Nothing

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        pageItems (elvPage vd) `shouldSatisfy` (not . null)
        let episodeIds = map Episodes.id (pageItems (elvPage vd))
        episodeIds `shouldSatisfy` elem (Episodes.id episodeModel)
