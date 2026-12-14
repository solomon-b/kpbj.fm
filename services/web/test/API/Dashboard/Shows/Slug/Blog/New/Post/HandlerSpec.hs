module API.Dashboard.Shows.Slug.Blog.New.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.New.Post.Handler (action)
import API.Dashboard.Shows.Slug.Blog.New.Post.Route (NewShowBlogPostForm (..))
import App.Handler.Combinators (unsafeAuthorizedShow)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.New.Post.Handler" $ do
      describe "action" $ do
        it "creates a show blog post" test_createsShowBlogPost

--------------------------------------------------------------------------------

-- | A minimal valid form for creating a new show blog post.
sampleForm :: NewShowBlogPostForm
sampleForm =
  NewShowBlogPostForm
    { nsbpfTitle = "My Test Post",
      nsbpfContent = "Post content goes here.",
      nsbpfExcerpt = Nothing,
      nsbpfStatus = Just "published",
      nsbpfTags = []
    }

--------------------------------------------------------------------------------

-- | A blog post for a show gets a valid post ID. The handler checks access
-- with 'App.Handler.Combinators.authorizeShow' before 'action' runs.
test_createsShowBlogPost :: TestDBConfig -> IO ()
test_createsShowBlogPost cfg = do
  userInsert <- mkUserInsert "blog-new-post-admin" UserMetadata.Admin

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (_userModel, userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog New Post Show" (Slug "blog-new-post-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
          pure (userMetaModel, showModel)
    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) sampleForm

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right (postId, _showModel) -> do
        -- Verify the post ID is a positive integer (DB assigned)
        ShowBlogPosts.unId postId `shouldSatisfy` (> 0)
