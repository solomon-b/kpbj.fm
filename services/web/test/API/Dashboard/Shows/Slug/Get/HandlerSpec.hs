{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Get.Handler (ShowDetailViewData (..), action)
import App.Handler.Combinators (unsafeAuthorizedShow)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

-- | The handler checks access to the show with
-- 'App.Handler.Combinators.authorizeShow' before 'action' runs.
-- "App.Auth.GateSpec" tests that check.
spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Get.Handler" $ do
      describe "action" $ do
        it "returns the show and the page" test_returnsShow

--------------------------------------------------------------------------------

-- | The action returns the show that the handler loaded, and the page from
-- the query string. The user does not host the show, and the action does not
-- check access.
test_returnsShow :: TestDBConfig -> IO ()
test_returnsShow cfg = do
  userInsert <- mkUserInsert "slug-get-staff" UserMetadata.Staff

  bracketAppM cfg $ do
    dbResult <- runDB $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
      (_userModel, userMetaModel) <- setupUserModels userInsert
      let showInsert = Shows.Insert "Slug Get Show" "slug-get-show" Nothing Nothing Shows.Active
      (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
      showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
      pure (userMetaModel, showModel)
    (userMetaModel, showModel) <- expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) (Just 2)
    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        Shows.id vd.sdvShowModel `shouldBe` Shows.id showModel
        vd.sdvPage `shouldBe` 2
