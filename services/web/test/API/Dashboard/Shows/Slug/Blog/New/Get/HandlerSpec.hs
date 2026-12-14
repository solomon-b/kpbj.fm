module API.Dashboard.Shows.Slug.Blog.New.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.New.Get.Handler (BlogNewViewData (..), action)
import App.Handler.Combinators (unsafeAuthorizedShow)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Domain.Types.Slug (Slug (..))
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

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.New.Get.Handler" $ do
      describe "action" $ do
        it "returns the form data for the show" test_returnsFormDataForShow

--------------------------------------------------------------------------------

-- | The form data holds the show that 'App.Handler.Combinators.authorizeShow'
-- checked. The handler checks access before 'action' runs.
test_returnsFormDataForShow :: TestDBConfig -> IO ()
test_returnsFormDataForShow cfg = do
  userInsert <- mkUserInsert "blog-new-get-host" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (_userModel, userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog New Get Show" (Slug "blog-new-get-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
          pure (userMetaModel, showModel)
    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel)

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> Shows.id (bnvShowModel vd) `shouldBe` Shows.id showModel
