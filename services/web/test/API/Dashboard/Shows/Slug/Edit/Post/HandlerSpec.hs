{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Edit.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Edit.Post.Handler (action)
import API.Dashboard.Shows.Slug.Edit.Post.Route (ShowEditForm (..))
import App.Auth.ShowGate (unsafeAuthorizedShow)
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, DayOfWeek (..), TimeOfDay (..), addDays, dayOfWeek, getCurrentTime, toGregorian, utctDay)
import Domain.Types.Slug (Slug (..))
import Domain.Types.Timezone (pacificDay)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.ShowSchedule qualified as ShowSchedule
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (HostAssignedData (..), Notification (..), decode)
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (insertTestEpisode, insertTestShowWithSchedule, insertTestUser)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert)
import Test.Handler.Monad (bracketAppM)
import Test.Handler.NotificationFixtures (inbox, setupHost)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotSatisfy, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Edit.Post.Handler" $ do
      describe "action" $ do
        it "updates show title when valid form submitted" test_updatesShowTitle
        it "updates show description when valid form submitted" test_updatesShowDescription
        it "sanitizes the show description before it stores it" test_sanitizesShowDescription
        it "preserves existing logo when sefLogoClear is False and no new file" test_preservesLogoUrl
        it "allows an unrelated edit when another show holds the same slot from a future date" test_unchangedScheduleSkipsConflictCheck
        it "leaves a pending schedule intact when only the title changes" test_titleEditPreservesPendingSchedule
        it "closes the schedule windows when the show is set inactive" test_deactivateClosesScheduleWindow
        it "rolls the whole schedule change back when an insert fails" test_failedScheduleInsertRollsBack
        it "closes the old slot and creates the new one when a slot changes" test_slotChangeClosesOldAndCreatesNew
        it "cancels a pending schedule when the submitted schedule differs" test_scheduleChangeCancelsPendingSchedule
        it "keeps the template and the episodes when only the replay time moves" test_replayChangeKeepsTemplate
        it "moves the episodes onto the new template when a replay change is deferred" test_deferredReplayChangeMigratesEpisodes
        it "reports the episodes detached when a pending schedule is cancelled" test_cancelPendingScheduleReportsDetachedEpisodes
        it "keeps the covered episodes when the weeks narrow" test_weeksNarrowKeepsCoveredEpisodes
        it "sends the new title and the new slug to a host added in a rename" test_renameNotifiesNewHostWithNewShow

--------------------------------------------------------------------------------

-- | Minimal valid edit form.
editForm :: Text -> Text -> ShowEditForm
editForm title status =
  ShowEditForm
    { sefTitle = title,
      sefDescription = "",
      sefTags = Nothing,
      sefLogoFile = Nothing,
      sefLogoClear = False,
      sefStatus = status,
      sefHosts = [],
      sefSchedulesJson = Nothing,
      sefScheduleStartDate = Nothing
    }

--------------------------------------------------------------------------------

-- | Submitting a valid edit form updates the show title in the database.
test_updatesShowTitle :: TestDBConfig -> IO ()
test_updatesShowTitle cfg = do
  userInsert <- mkUserInsert "edit-title" UserMetadata.Staff

  let originalSlug = Slug "edit-title-show"
  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Original Title",
            Shows.siSlug = originalSlug,
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }

  let newTitle = "Updated Show Title"
  let form = editForm newTitle "active"

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure
      (showId, _templateId) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId)

    (userMetaModel, showModel, showId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right _ -> pure ()

    -- Fetch by ID (stable) rather than by generated slug (brittle)
    updatedShowResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowById showId)

    liftIO $ do
      updatedShowResult' <- expectSetupRight updatedShowResult
      case updatedShowResult' of
        Nothing -> expectationFailure "Expected updated show to exist in DB but got Nothing"
        Just s -> Shows.title s `shouldBe` newTitle

-- | Submitting a form with a description stores it on the show.
test_updatesShowDescription :: TestDBConfig -> IO ()
test_updatesShowDescription cfg = do
  userInsert <- mkUserInsert "edit-desc" UserMetadata.Staff

  let showSlug = Slug "edit-desc-show"
  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Edit Desc Show",
            Shows.siSlug = showSlug,
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
  let form =
        (editForm "Edit Desc Show" "active")
          { sefDescription = "Updated description text."
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure
      (showId, _templateId) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel)

    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right _ -> pure ()

    updatedShowResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowBySlug showSlug)

    liftIO $ do
      updatedShowResult' <- expectSetupRight updatedShowResult
      case updatedShowResult' of
        Nothing -> expectationFailure "Expected updated show to exist in DB but got Nothing"
        Just s -> Shows.description s `shouldBe` Just "Updated description text."

-- | The edit handler sanitizes the description before it stores it.
test_sanitizesShowDescription :: TestDBConfig -> IO ()
test_sanitizesShowDescription cfg = do
  userInsert <- mkUserInsert "edit-desc-xss" UserMetadata.Staff

  let showSlug = Slug "edit-desc-xss-show"
  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Edit Desc XSS Show",
            Shows.siSlug = showSlug,
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
  let form =
        (editForm "Edit Desc XSS Show" "active")
          { sefDescription = "<script>x</script>Safe description."
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure
      (showId, _templateId) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel)

    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right _ -> pure ()

    updatedShowResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowBySlug showSlug)

    liftIO $ do
      updatedShowResult' <- expectSetupRight updatedShowResult
      case updatedShowResult' >>= Shows.description of
        Nothing -> expectationFailure "Expected the updated show to have a description"
        Just description -> do
          description `shouldNotSatisfy` Text.isInfixOf "<script"
          description `shouldSatisfy` Text.isInfixOf "Safe description."

-- | When sefLogoClear is False and no new file is uploaded, the existing logo
-- URL is preserved on the show.
test_preservesLogoUrl :: TestDBConfig -> IO ()
test_preservesLogoUrl cfg = do
  userInsert <- mkUserInsert "edit-logo" UserMetadata.Staff

  let showSlug = Slug "edit-logo-show"
  let originalLogoUrl = Just "https://cdn.example.com/logo.png"
  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Edit Logo Show",
            Shows.siSlug = showSlug,
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = originalLogoUrl,
            Shows.siStatus = Shows.Active
          }
  let form =
        (editForm "Edit Logo Show" "active")
          { sefLogoClear = False,
            sefLogoFile = Nothing
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure
      (showId, _templateId) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel)

    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right _ -> pure ()

    updatedShowResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowBySlug showSlug)

    liftIO $ do
      updatedShowResult' <- expectSetupRight updatedShowResult
      case updatedShowResult' of
        Nothing -> expectationFailure "Expected updated show to exist in DB but got Nothing"
        Just s -> Shows.logoUrl s `shouldBe` originalLogoUrl

-- | An edit that leaves the schedule alone is not conflict-checked, so it goes
-- through even when another show holds the same slot from a future date.
--
-- The edit form always re-posts the show's current slots. Conflict-checking every
-- edit would reject the title change below, because the other show's pending
-- booking overlaps the re-posted slot, and would leave this show uneditable.
test_unchangedScheduleSkipsConflictCheck :: TestDBConfig -> IO ()
test_unchangedScheduleSkipsConflictCheck cfg = do
  userInsert <- mkUserInsert "edit-pending-slot" UserMetadata.Staff
  today <- utctDay <$> getCurrentTime

  let showSlug = Slug "edit-pending-slot-show"
      showInsert =
        Shows.Insert
          { Shows.siTitle = "Thursday Night Show",
            Shows.siSlug = showSlug,
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      otherShowInsert =
        Shows.Insert
          { Shows.siTitle = "Incoming Thursday Show",
            Shows.siSlug = Slug "edit-pending-slot-other-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      -- Both shows sit on Thursday 20:00-21:00.
      thursdayNight =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Thursday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 20 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 21 0 0
          }
      newTitle = "Thursday Night Show Renamed"
      -- The form re-posts the show's current slot verbatim. Only the title changes.
      form =
        (editForm newTitle "active")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"thursday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"20:00\",\"duration\":60,\"replayTime\":null}]"
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      -- The show being edited holds the slot today.
      (showId, templateId) <- insertTestShowWithSchedule showInsert thursdayNight
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      -- Another show holds the same slot from 30 days out, open-ended.
      (_otherShowId, otherTemplateId) <- insertTestShowWithSchedule otherShowInsert thursdayNight
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert otherTemplateId (addDays 30 today) Nothing)

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId)

    (userMetaModel, showModel, showId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right _ -> pure ()

    updatedShowResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowById showId)

    liftIO $ do
      updatedShowResult' <- expectSetupRight updatedShowResult
      case updatedShowResult' of
        Nothing -> expectationFailure "Expected updated show to exist in DB but got Nothing"
        Just s -> Shows.title s `shouldBe` newTitle

-- | A title-only edit must not destroy the show's pending schedule.
--
-- The edit form is populated from the pending templates when a pending schedule
-- exists, so an unrelated save re-posts the pending slots verbatim. Diffing those
-- against the active templates reports a change, which cancelled the pending and
-- orphaned any episode already booked against it. Cancelling collapses the validity
-- to the empty window @[from, from)@, which no date satisfies, so those episodes go
-- silent with no warning.
test_titleEditPreservesPendingSchedule :: TestDBConfig -> IO ()
test_titleEditPreservesPendingSchedule cfg = do
  userInsert <- mkUserInsert "edit-keeps-pending" UserMetadata.Staff
  today <- utctDay <$> getCurrentTime

  let changeoverDate = addDays 30 today
      showInsert =
        Shows.Insert
          { Shows.siTitle = "Monday Morning Show",
            Shows.siSlug = Slug "edit-keeps-pending-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      -- Currently airing slot, closed out on the changeover date.
      mondayMorning =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Monday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 9 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 10 0 0
          }
      -- Pending slot that takes over on the changeover date.
      tuesdayAfternoon =
        mondayMorning
          { ShowSchedule.stiDayOfWeek = Tuesday,
            ShowSchedule.stiStartTime = TimeOfDay 15 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 16 0 0
          }
      newTitle = "Monday Morning Show Renamed"
      -- What the edit form posts back: the pending slot and its start date, untouched.
      form =
        (editForm newTitle "active")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"tuesday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"15:00\",\"duration\":60,\"replayTime\":null}]",
            sefScheduleStartDate = Just (Text.pack (show changeoverDate))
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, activeTemplateId) <- insertTestShowWithSchedule showInsert mondayMorning
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity
            (ShowSchedule.ValidityInsert activeTemplateId (addDays (-30) today) (Just changeoverDate))

      pendingTemplateId <-
        TRX.statement () $
          ShowSchedule.insertScheduleTemplate tuesdayAfternoon {ShowSchedule.stiShowId = showId}
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert pendingTemplateId changeoverDate Nothing)

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, pendingTemplateId)

    (userMetaModel, showModel, pendingTemplateId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right _ -> pure ()

    validityResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate pendingTemplateId)

    liftIO $ do
      validities <- expectSetupRight validityResult
      case validities of
        [] -> expectationFailure "Expected the pending template to still have a validity period"
        (v : _) ->
          -- Still open-ended. A cancelled pending would read Just changeoverDate here.
          v.stvEffectiveUntil `shouldBe` Nothing

-- | Setting a show inactive closes its schedule windows.
--
-- The close runs as step 9, after the schedule diff in step 8. Step 8 recreates any
-- submitted slot it cannot find among the active templates, so a close placed before
-- it would be undone on the same save. This test fails if the two steps swap.
--
-- An inactive show that keeps an open window can be reactivated onto a slot another
-- show has taken since, because the conflict check skips inactive shows.
test_deactivateClosesScheduleWindow :: TestDBConfig -> IO ()
test_deactivateClosesScheduleWindow cfg = do
  userInsert <- mkUserInsert "edit-deactivate" UserMetadata.Staff
  today <- utctDay <$> getCurrentTime

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Retiring Show",
            Shows.siSlug = Slug "edit-deactivate-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      wednesdayNoon =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Wednesday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 12 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 13 0 0
          }
      -- The form re-posts the show's current slot. Only the status changes.
      form =
        (editForm "Retiring Show" "inactive")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"wednesday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"12:00\",\"duration\":60,\"replayTime\":null}]"
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert wednesdayNoon
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId)

    (userMetaModel, showModel, showId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right _ -> pure ()

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
          validities <- traverse (\t -> TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate t.stId)) templates
          pure (concat validities)

    liftIO $ do
      validities <- expectSetupRight afterResult
      case validities of
        [] -> expectationFailure "Expected the show to still have a validity period"
        _ ->
          -- Every window is closed. An open one means step 9 ran before step 8, or
          -- did not run at all.
          filter (\v -> isNothing v.stvEffectiveUntil) validities `shouldBe` []

-- | A failed template insert leaves the show's schedule and episodes untouched.
--
-- The schedule diff ends the removed template's validity and clears both
-- @schedule_template_id@ and @air_date@ from its upcoming episodes, then inserts
-- the replacement. Run as separate statements those removals commit on their own, so
-- a failed insert leaves the show with no schedule and its episodes stripped of their
-- air times, with nothing to recover them from. They all run in one transaction now.
--
-- The failure is forced with a CHECK constraint added to this test's own database,
-- rejecting the end time the replacement slot carries. No form value can reach the
-- database and fail any more: 'parseScheduleSlot' now validates the weeks, the time
-- picker cannot produce @24:00@, and the show exists so the foreign key holds. In
-- production the trigger is an infrastructure failure landing between the removal and
-- the insert, which a test cannot stage. What matters here is that some statement in
-- the middle fails, not which one.
test_failedScheduleInsertRollsBack :: TestDBConfig -> IO ()
test_failedScheduleInsertRollsBack cfg = do
  userInsert <- mkUserInsert "edit-rollback" UserMetadata.Staff
  now <- getCurrentTime
  let today = utctDay now
      episodeAirsAt = addDays 7 today

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Rollback Show",
            Shows.siSlug = Slug "edit-rollback-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      mondayEvening =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Monday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 20 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 22 0 0
          }
      -- Same day and start, half the duration, so the diff reads it as one slot
      -- removed and one added. The replacement ends at 21:00, which the constraint
      -- below rejects. The original ends at 22:00 and stays valid.
      form =
        (editForm "Rollback Show" "active")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"monday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"20:00\",\"duration\":60,\"replayTime\":null}]"
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert mondayEvening
      validityId <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      -- Fails the replacement insert only. withTestDB gives each test its own
      -- database, so this does not escape.
      TRX.sql "ALTER TABLE schedule_templates ADD CONSTRAINT test_reject_replacement CHECK (end_time <> TIME '21:00')"

      episodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just templateId,
              Episodes.eiAirDate = Just episodeAirsAt,
              Episodes.eiCreatedBy = userId
            }

      -- Read the air date back from the row, so the assertion compares what the
      -- database holds rather than what the fixture asked for.
      storedAirsAt <-
        TRX.statement () (Episodes.getEpisodeById episodeId)
          >>= maybe (error "episode not found") (pure . (.airDate))

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, templateId, validityId, episodeId, storedAirsAt)

    (userMetaModel, showModel, templateId, _validityId, episodeId, storedAirsAt) <-
      liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left (DatabaseError _) -> pure ()
      Left err -> expectationFailure $ "Expected a DatabaseError but got: " <> show err
      Right _ -> expectationFailure "Expected the edit to fail on the schedule insert"

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          validities <- TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate templateId)
          episode <- TRX.statement () (Episodes.getEpisodeById episodeId)
          pure (validities, episode)

    liftIO $ do
      (validities, mEpisode) <- expectSetupRight afterResult

      -- The original slot is still open. An end date here means the removal committed
      -- without its replacement.
      map (.stvEffectiveUntil) validities `shouldBe` [Nothing]

      case mEpisode of
        Nothing -> expectationFailure "Expected the episode to still exist"
        Just episode -> do
          -- The episode keeps its slot. A NULL here is unrecoverable: nothing records
          -- what the air time used to be.
          episode.scheduleTemplateId `shouldBe` Just templateId
          episode.airDate `shouldBe` storedAirsAt

-- | Changing a slot closes the old template and creates the replacement.
--
-- This is the path the whole schedule diff exists for, and the only edit test that
-- reaches it. Every other case in this module re-posts the show's current slots, so
-- 'schedulesMatch' short-circuits and the transaction runs no statements at all.
--
-- It covers the removal loop in @updateScheduleTemplates@ (end the validity, detach
-- the upcoming episodes) and the success path of @insertScheduleSlot@ (write the
-- template and its open-ended validity).
test_slotChangeClosesOldAndCreatesNew :: TestDBConfig -> IO ()
test_slotChangeClosesOldAndCreatesNew cfg = do
  userInsert <- mkUserInsert "edit-slot-change" UserMetadata.Staff
  now <- getCurrentTime
  -- The handler dates the change with the Pacific day, which is not the UTC day for
  -- part of each day.
  let today = pacificDay now
      episodeAirsAt = addDays 7 today

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Slot Change Show",
            Shows.siSlug = Slug "edit-slot-change-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      thursdayTwoHours =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Thursday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 14 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 16 0 0
          }
      -- Same day, same start, half the duration. The slot signature changes, so the
      -- diff reads it as one slot removed and one added.
      form =
        (editForm "Slot Change Show" "active")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"thursday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"14:00\",\"duration\":60,\"replayTime\":null}]"
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, oldTemplateId) <- insertTestShowWithSchedule showInsert thursdayTwoHours
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert oldTemplateId (addDays (-30) today) Nothing)

      episodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just oldTemplateId,
              Episodes.eiAirDate = Just episodeAirsAt,
              Episodes.eiCreatedBy = userId
            }

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId, oldTemplateId, episodeId)

    (userMetaModel, showModel, showId, oldTemplateId, episodeId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right (_, _, unscheduled) ->
        -- The detached episode is reported so the flash can name it.
        map (.uerId) unscheduled `shouldBe` [episodeId]

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          oldValidities <- TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate oldTemplateId)
          templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
          newValidities <-
            traverse
              (\t -> TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate t.stId))
              (filter (\t -> t.stId /= oldTemplateId) templates)
          episode <- TRX.statement () (Episodes.getEpisodeById episodeId)
          pure (oldValidities, filter (\t -> t.stId /= oldTemplateId) templates, concat newValidities, episode)

    liftIO $ do
      (oldValidities, newTemplates, newValidities, mEpisode) <- expectSetupRight afterResult

      -- The old slot stops on the change date rather than being deleted, so past
      -- airings keep their template.
      map (.stvEffectiveUntil) oldValidities `shouldBe` [Just today]

      -- Exactly one replacement, carrying the submitted end time.
      map (.stEndTime) newTemplates `shouldBe` [TimeOfDay 15 0 0]
      map (.stStartTime) newTemplates `shouldBe` [TimeOfDay 14 0 0]

      -- Open-ended from the change date. A template with no validity never airs.
      map (.stvEffectiveFrom) newValidities `shouldBe` [today]
      map (.stvEffectiveUntil) newValidities `shouldBe` [Nothing]

      case mEpisode of
        Nothing -> expectationFailure "Expected the episode to still exist"
        Just episode -> do
          -- Detached, not deleted. It keeps its audio and shows as UNSCHEDULED.
          episode.scheduleTemplateId `shouldBe` Nothing
          episode.airDate `shouldBe` Nothing

-- | A genuinely different schedule cancels the pending one before applying the diff.
--
-- 'test_titleEditPreservesPendingSchedule' covers the case where the form re-posts the
-- pending slots and nothing should happen. This is the other half: once the submitted
-- schedule differs, @cancelPendingSchedule@ has to collapse the pending validity to
-- the empty window @[from, from)@ and detach anything booked against it.
--
-- An episode left pointing at a cancelled pending is invisible to the airing query and
-- would broadcast as silence, so the detach is the part that matters.
test_scheduleChangeCancelsPendingSchedule :: TestDBConfig -> IO ()
test_scheduleChangeCancelsPendingSchedule cfg = do
  userInsert <- mkUserInsert "edit-cancel-pending" UserMetadata.Staff
  now <- getCurrentTime
  let today = pacificDay now
      changeoverDate = addDays 30 today

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Pending Cancel Show",
            Shows.siSlug = Slug "edit-cancel-pending-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      mondayMorning =
        defaultScheduleInsert
          { ShowSchedule.stiDayOfWeek = Monday,
            ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
            ShowSchedule.stiStartTime = TimeOfDay 9 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 10 0 0
          }
      tuesdayAfternoon =
        mondayMorning
          { ShowSchedule.stiDayOfWeek = Tuesday,
            ShowSchedule.stiStartTime = TimeOfDay 15 0 0,
            ShowSchedule.stiEndTime = TimeOfDay 16 0 0
          }
      -- Neither the active slot nor the pending one. This is a real change.
      form =
        (editForm "Pending Cancel Show" "active")
          { sefSchedulesJson =
              Just "[{\"dayOfWeek\":\"friday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"18:00\",\"duration\":60,\"replayTime\":null}]"
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, activeTemplateId) <- insertTestShowWithSchedule showInsert mondayMorning
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity
            (ShowSchedule.ValidityInsert activeTemplateId (addDays (-30) today) (Just changeoverDate))

      pendingTemplateId <-
        TRX.statement () $
          ShowSchedule.insertScheduleTemplate tuesdayAfternoon {ShowSchedule.stiShowId = showId}
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert pendingTemplateId changeoverDate Nothing)

      -- Booked against the pending slot, which is offered by the upload form.
      pendingEpisodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just pendingTemplateId,
              Episodes.eiAirDate = Just (addDays 35 today),
              Episodes.eiCreatedBy = userId
            }

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, pendingTemplateId, pendingEpisodeId)

    (userMetaModel, showModel, pendingTemplateId, pendingEpisodeId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right _ -> pure ()

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          pendingValidities <- TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate pendingTemplateId)
          episode <- TRX.statement () (Episodes.getEpisodeById pendingEpisodeId)
          pure (pendingValidities, episode)

    liftIO $ do
      (pendingValidities, mEpisode) <- expectSetupRight afterResult

      -- Cancelled means effective_until = effective_from, an empty window no date
      -- satisfies. Still Nothing here means cancelPendingSchedule never ran.
      map (.stvEffectiveUntil) pendingValidities `shouldBe` [Just changeoverDate]
      map (.stvEffectiveFrom) pendingValidities `shouldBe` [changeoverDate]

      case mEpisode of
        Nothing -> expectationFailure "Expected the pending episode to still exist"
        Just episode ->
          -- Detached rather than left pointing at a window that never opens.
          episode.scheduleTemplateId `shouldBe` Nothing

--------------------------------------------------------------------------------
-- Replay-time changes

-- | The first Monday on or after a date.
--
-- A week holds one Monday, so the search ends within 7 days.
nextMonday :: Day -> Day
nextMonday d
  | dayOfWeek d == Monday = d
  | otherwise = nextMonday (addDays 1 d)

-- | A show that airs Monday 20:00 to 22:00 and replays at 02:00.
mondayNightWithReplay :: ShowSchedule.ScheduleTemplateInsert
mondayNightWithReplay =
  defaultScheduleInsert
    { ShowSchedule.stiDayOfWeek = Monday,
      ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
      ShowSchedule.stiStartTime = TimeOfDay 20 0 0,
      ShowSchedule.stiEndTime = TimeOfDay 22 0 0,
      ShowSchedule.stiReplayStartTime = Just (TimeOfDay 2 0 0)
    }

-- | The same slot with the replay moved to 03:00. Nothing else differs.
replayMovedJson :: Text
replayMovedJson =
  "[{\"dayOfWeek\":\"monday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"20:00\",\"duration\":120,\"replayTime\":\"03:00\"}]"

-- | A replay change keeps the template, so every episode keeps its slot.
--
-- The diff used to compare the whole slot, so a replay change read as one slot
-- removed and one added. That closed the validity window and detached every
-- upcoming episode. The primary window does not move, so no episode loses its
-- airing and none of that is correct.
test_replayChangeKeepsTemplate :: TestDBConfig -> IO ()
test_replayChangeKeepsTemplate cfg = do
  userInsert <- mkUserInsert "edit-replay-now" UserMetadata.Staff
  now <- getCurrentTime
  let today = utctDay now
      airDay = nextMonday (addDays 7 today)
      episodeAirsAt = airDay

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Replay Now Show",
            Shows.siSlug = Slug "edit-replay-now-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      form = (editForm "Replay Now Show" "active") {sefSchedulesJson = Just replayMovedJson}

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert mondayNightWithReplay
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      episodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just templateId,
              Episodes.eiAirDate = Just episodeAirsAt,
              Episodes.eiCreatedBy = userId
            }
      storedAirsAt <-
        TRX.statement () (Episodes.getEpisodeById episodeId)
          >>= maybe (error "episode not found") (pure . (.airDate))

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId, templateId, episodeId, storedAirsAt)

    (userMetaModel, showModel, showId, templateId, episodeId, storedAirsAt) <-
      liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      -- No episode is detached, so the flash reports none.
      Right (_, _, unscheduled) -> unscheduled `shouldBe` []

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
          episode <- TRX.statement () (Episodes.getEpisodeById episodeId)
          pure (templates, episode)

    liftIO $ do
      (templates, mEpisode) <- expectSetupRight afterResult

      -- One template, still the original one, carrying the new replay time.
      map (.stId) templates `shouldBe` [templateId]
      map (.stReplayStartTime) templates `shouldBe` [Just (TimeOfDay 3 0 0)]

      case mEpisode of
        Nothing -> expectationFailure "Expected the episode to still exist"
        Just episode -> do
          episode.scheduleTemplateId `shouldBe` Just templateId
          episode.airDate `shouldBe` storedAirsAt

-- | A deferred replay change writes a second template and moves the episodes.
--
-- The old replay time runs until the change date, so the two times need two rows.
-- The upcoming episodes move onto the new row and keep their air times. The old
-- code detached them and cleared @air_date@, which loses the airing.
test_deferredReplayChangeMigratesEpisodes :: TestDBConfig -> IO ()
test_deferredReplayChangeMigratesEpisodes cfg = do
  userInsert <- mkUserInsert "edit-replay-later" UserMetadata.Staff
  now <- getCurrentTime
  let today = utctDay now
      changeDate = addDays 14 today
      airDay = nextMonday (addDays 21 today)
      episodeAirsAt = airDay

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Replay Later Show",
            Shows.siSlug = Slug "edit-replay-later-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      form =
        (editForm "Replay Later Show" "active")
          { sefSchedulesJson = Just replayMovedJson,
            sefScheduleStartDate = Just (Text.pack (show changeDate))
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert mondayNightWithReplay
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      episodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just templateId,
              Episodes.eiAirDate = Just episodeAirsAt,
              Episodes.eiCreatedBy = userId
            }
      storedAirsAt <-
        TRX.statement () (Episodes.getEpisodeById episodeId)
          >>= maybe (error "episode not found") (pure . (.airDate))

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId, templateId, episodeId, storedAirsAt)

    (userMetaModel, showModel, showId, templateId, episodeId, storedAirsAt) <-
      liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      -- The episodes move rather than detach, so the flash reports none.
      Right (_, _, unscheduled) -> unscheduled `shouldBe` []

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
          oldValidities <- TRX.statement () (ShowSchedule.getValidityPeriodsForTemplate templateId)
          episode <- TRX.statement () (Episodes.getEpisodeById episodeId)
          pure (templates, oldValidities, episode)

    liftIO $ do
      (templates, oldValidities, mEpisode) <- expectSetupRight afterResult

      -- The old template closes on the change date. The new one carries the new
      -- replay time.
      map (.stvEffectiveUntil) oldValidities `shouldBe` [Just changeDate]
      map (.stReplayStartTime) (filter (\t -> t.stId /= templateId) templates)
        `shouldBe` [Just (TimeOfDay 3 0 0)]

      case (mEpisode, filter (\t -> t.stId /= templateId) templates) of
        (Just episode, [newTemplate]) -> do
          -- The episode moved, and it kept its air time.
          episode.scheduleTemplateId `shouldBe` Just newTemplate.stId
          episode.airDate `shouldBe` storedAirsAt
        (Nothing, _) -> expectationFailure "Expected the episode to still exist"
        (_, other) -> expectationFailure $ "Expected exactly one new template, got " <> show (length other)

-- | The same slot with the replay moved to 04:00. Nothing else differs.
replayMovedAgainJson :: Text
replayMovedAgainJson =
  "[{\"dayOfWeek\":\"monday\",\"weeksOfMonth\":[1,2,3,4,5],\"startTime\":\"20:00\",\"duration\":120,\"replayTime\":\"04:00\"}]"

-- | Cancelling a pending schedule reports the episodes it detached.
--
-- A second schedule edit cancels the pending slot from the first one. Episodes
-- booked against that slot lose their air time, and the save used to report none
-- of them, because the detach discarded its own result. Staff saw a plain success
-- and had no way to learn which episodes needed a new slot.
--
-- The detach itself is a separate question. This test pins the report only.
test_cancelPendingScheduleReportsDetachedEpisodes :: TestDBConfig -> IO ()
test_cancelPendingScheduleReportsDetachedEpisodes cfg = do
  userInsert <- mkUserInsert "edit-cancel-pending" UserMetadata.Staff
  now <- getCurrentTime
  let today = utctDay now
      changeDate = addDays 14 today
      airDay = nextMonday (addDays 21 today)
      episodeAirsAt = airDay

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Cancel Pending Show",
            Shows.siSlug = Slug "edit-cancel-pending-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      startDateText = Just (Text.pack (show changeDate))
      firstForm =
        (editForm "Cancel Pending Show" "active")
          { sefSchedulesJson = Just replayMovedJson,
            sefScheduleStartDate = startDateText
          }
      secondForm =
        (editForm "Cancel Pending Show" "active")
          { sefSchedulesJson = Just replayMovedAgainJson,
            sefScheduleStartDate = startDateText
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert mondayNightWithReplay
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      episodeId <-
        insertTestEpisode
          Episodes.Insert
            { Episodes.eiId = showId,
              Episodes.eiDescription = Nothing,
              Episodes.eiAudioFilePath = Nothing,
              Episodes.eiAudioFileSize = Nothing,
              Episodes.eiAudioMimeType = Nothing,
              Episodes.eiDurationSeconds = Nothing,
              Episodes.eiArtworkUrl = Nothing,
              Episodes.eiScheduleTemplateId = Just templateId,
              Episodes.eiAirDate = Just episodeAirsAt,
              Episodes.eiCreatedBy = userId
            }

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, episodeId)

    (userMetaModel, showModel, episodeId) <- liftIO $ expectSetupRight dbResult

    -- Save 1 defers the replay change, so the episode moves onto a pending slot.
    -- It also changes the show, so save 2 loads the show again, as the next
    -- request does.
    firstResult <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) firstForm
    firstUnscheduled <- case firstResult of
      Left err -> error $ "Expected the first edit to succeed but got Left: " <> show err
      Right (_, _, unscheduled) -> pure unscheduled
    liftIO $ firstUnscheduled `shouldBe` []

    showResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (Shows.getShowById showModel.id)
    showAfterFirst <- liftIO (expectSetupRight showResult) >>= maybe (error "show not found") pure

    -- Save 2 retimes the replay again, which cancels the pending slot.
    secondResult <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showAfterFirst) secondForm
    liftIO $ case secondResult of
      Left err -> expectationFailure $ "Expected the second edit to succeed but got Left: " <> show err
      Right (_, _, unscheduled) ->
        map (.uerId) unscheduled `shouldBe` [episodeId]

-- | A show that airs Monday 20:00 to 22:00 every week, with no replay.
mondayNightEveryWeek :: ShowSchedule.ScheduleTemplateInsert
mondayNightEveryWeek =
  defaultScheduleInsert
    { ShowSchedule.stiDayOfWeek = Monday,
      ShowSchedule.stiWeeksOfMonth = [1, 2, 3, 4, 5],
      ShowSchedule.stiStartTime = TimeOfDay 20 0 0,
      ShowSchedule.stiEndTime = TimeOfDay 22 0 0,
      ShowSchedule.stiReplayStartTime = Nothing
    }

-- | The same slot narrowed to the first week of the month.
firstWeekOnlyJson :: Text
firstWeekOnlyJson =
  "[{\"dayOfWeek\":\"monday\",\"weeksOfMonth\":[1],\"startTime\":\"20:00\",\"duration\":120,\"replayTime\":null}]"

-- | The first Monday after a date whose day of the month is in the first week.
--
-- Adding 14 days to it gives a Monday in the third week of the same month. So the
-- pair gives one recurrence two dates that a narrower week set can separate.
firstWeekMondayAfter :: Day -> Day
firstWeekMondayAfter from =
  let monday = nextMonday (addDays 1 from)
      (_, _, dayOfMonth) = toGregorian monday
   in if dayOfMonth <= 7 then monday else firstWeekMondayAfter monday

-- | Narrowing the weeks keeps the episodes the new week set still covers.
--
-- The show airs every week and narrows to the first week only. One upcoming episode
-- sits in the first week of its month and one in the third. The first keeps its
-- airing, because the show still holds Monday 20:00 on that date. The second has no
-- date left to air on, so it is detached and named in the flash.
--
-- The diff used to key on the weeks, so a narrowing read as one slot removed and one
-- added, and every upcoming episode lost its slot. The window does not move here.
-- Only the set of dates it recurs on gets smaller.
test_weeksNarrowKeepsCoveredEpisodes :: TestDBConfig -> IO ()
test_weeksNarrowKeepsCoveredEpisodes cfg = do
  userInsert <- mkUserInsert "edit-weeks-narrow" UserMetadata.Staff
  now <- getCurrentTime
  let today = utctDay now
      firstWeekMonday = firstWeekMondayAfter today
      thirdWeekMonday = addDays 14 firstWeekMonday

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Weeks Narrow Show",
            Shows.siSlug = Slug "edit-weeks-narrow-show",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      form = (editForm "Weeks Narrow Show" "active") {sefSchedulesJson = Just firstWeekOnlyJson}
      episodeOn airDay templateId userId =
        Episodes.Insert
          { Episodes.eiId = Shows.Id 0,
            Episodes.eiDescription = Nothing,
            Episodes.eiAudioFilePath = Nothing,
            Episodes.eiAudioFileSize = Nothing,
            Episodes.eiAudioMimeType = Nothing,
            Episodes.eiDurationSeconds = Nothing,
            Episodes.eiArtworkUrl = Nothing,
            Episodes.eiScheduleTemplateId = Just templateId,
            Episodes.eiAirDate = Just airDay,
            Episodes.eiCreatedBy = userId
          }

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure

      (showId, templateId) <- insertTestShowWithSchedule showInsert mondayNightEveryWeek
      _ <-
        TRX.statement () $
          ShowSchedule.insertValidity (ShowSchedule.ValidityInsert templateId (addDays (-30) today) Nothing)

      firstWeekId <- insertTestEpisode (episodeOn firstWeekMonday templateId userId) {Episodes.eiId = showId}
      thirdWeekId <- insertTestEpisode (episodeOn thirdWeekMonday templateId userId) {Episodes.eiId = showId}

      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel, showId, templateId, firstWeekId, thirdWeekId)

    (userMetaModel, showModel, showId, templateId, firstWeekId, thirdWeekId) <-
      liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      -- Only the episode on the dropped date is reported.
      Right (_, _, unscheduled) -> map (.uerId) unscheduled `shouldBe` [thirdWeekId]

    afterResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $ do
          templates <- TRX.statement () (ShowSchedule.getScheduleTemplatesForShow showId)
          firstWeekEp <- TRX.statement () (Episodes.getEpisodeById firstWeekId)
          thirdWeekEp <- TRX.statement () (Episodes.getEpisodeById thirdWeekId)
          pure (templates, firstWeekEp, thirdWeekEp)

    liftIO $ do
      (templates, mFirstWeek, mThirdWeek) <- expectSetupRight afterResult

      -- The old template stays as the record of the weeks it aired, and the new one
      -- carries the narrower set.
      case filter ((/= templateId) . (.stId)) templates of
        [newTemplate] -> do
          newTemplate.stWeeksOfMonth `shouldBe` [1]
          newTemplate.stStartTime `shouldBe` TimeOfDay 20 0 0
          case mFirstWeek of
            Nothing -> expectationFailure "Expected the first-week episode to still exist"
            Just episode -> do
              -- It moved to the new template and kept its date, so it airs as before.
              episode.scheduleTemplateId `shouldBe` Just newTemplate.stId
              episode.airDate `shouldBe` Just firstWeekMonday
        other -> expectationFailure $ "Expected exactly one new template, got " <> show (length other)

      case mThirdWeek of
        Nothing -> expectationFailure "Expected the third-week episode to still exist"
        Just episode -> do
          -- No date left to air on, so it holds no slot at all.
          episode.scheduleTemplateId `shouldBe` Nothing
          episode.airDate `shouldBe` Nothing

--------------------------------------------------------------------------------

-- | Staff rename a show and add a host in one save. The notification of the
-- new host has the title and the slug after the edit, so its link opens the
-- show.
test_renameNotifiesNewHostWithNewShow :: TestDBConfig -> IO ()
test_renameNotifiesNewHostWithNewShow cfg = do
  userInsert <- mkUserInsert "edit-rename-host" UserMetadata.Staff
  newHost <- setupHost cfg "rename-new-host"

  let showInsert =
        Shows.Insert
          { Shows.siTitle = "Old Name",
            Shows.siSlug = Slug "old-name",
            Shows.siDescription = Nothing,
            Shows.siLogoUrl = Nothing,
            Shows.siStatus = Shows.Active
          }
      form = (editForm "Renamed Show" "active") {sefHosts = [newHost]}

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      userId <- insertTestUser userInsert
      userMetaModel <-
        TRX.statement () (UserMetadata.getUserMetadata userId)
          >>= maybe (error "metadata not found") pure
      (showId, _templateId) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <-
        TRX.statement () (Shows.getShowById showId)
          >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel)

    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) form

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected the edit to succeed but got Left: " <> show err
      Right _ -> pure ()

  rows <- inbox cfg newHost
  case [decode (Notifications.mKind row) (Notifications.mPayload row) | row <- rows] of
    [Right (HostAssigned payload)] -> do
      hadShowTitle payload `shouldBe` "Renamed Show"
      hadShowSlug payload `shouldBe` Slug "renamed-show"
    other -> expectationFailure $ "Expected one HostAssigned notification, got " <> show other
