{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Get.Handler (BlogListViewData (..), action)
import App.Auth.ShowGate (unsafeAuthorizedShow)
import App.Handler.Error ()
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Domain.Types.Page (Page (..))
import Domain.Types.PageNumber (PageNumber)
import Domain.Types.PostStatus (BlogPostStatus (..))
import Domain.Types.Slug (Slug (..))
import Domain.Types.Slug qualified as Slug
import Effects.Database.Class (MonadDB (..))
import Effects.Database.Tables.ShowBlogPosts qualified as ShowBlogPosts
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Test.Database.Helpers (insertTestShowBlogPost, insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

-- | The handler checks access to the show with
-- 'App.Auth.ShowGate.ShowGate' before 'action' runs.
-- "App.Auth.GateSpec" tests that check.
spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.Get.Handler" $ do
      describe "action" $ do
        it "returns no posts for a show with no blog posts" test_emptyBlogListForShowWithNoPosts
        it "returns blog posts for a show" test_returnsBlogPostsForShow
        it "defaults to page 1 when maybePage is Nothing" test_paginationDefaultsToPageOne

--------------------------------------------------------------------------------
--------------------------------------------------------------------------------

-- | A show with no blog posts gives an empty list.
test_emptyBlogListForShowWithNoPosts :: TestDBConfig -> IO ()
test_emptyBlogListForShowWithNoPosts cfg =
  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          let showInsert = Shows.Insert "Blog Get Empty Show" (Slug "blog-get-empty-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
    showModel <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action (unsafeAuthorizedShow showModel) Nothing

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        Shows.id (blvCurrentShow vd) `shouldBe` Shows.id showModel
        pageItems (blvPage vd) `shouldBe` []
        pageNext (blvPage vd) `shouldBe` Nothing

-- | Inserts a show blog post and verifies it appears.
test_returnsBlogPostsForShow :: TestDBConfig -> IO ()
test_returnsBlogPostsForShow cfg = do
  userInsert <- mkUserInsert "blog-get-posts" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Get Posts Show" (Slug "blog-get-posts-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert

          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = showId,
                    ShowBlogPosts.sbpiTitle = "Test Blog Post",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Test Blog Post",
                    ShowBlogPosts.sbpiContent = "Some content here.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Published
                  }
          _ <- insertTestShowBlogPost postInsert

          TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
    showModel <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action (unsafeAuthorizedShow showModel) Nothing

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        length (pageItems (blvPage vd)) `shouldBe` 1
        pageNext (blvPage vd) `shouldBe` Nothing

-- | Calling action with Nothing for maybePage yields blvPage = 1.
test_paginationDefaultsToPageOne :: TestDBConfig -> IO ()
test_paginationDefaultsToPageOne cfg =
  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          let showInsert = Shows.Insert "Blog Get Page Show" (Slug "blog-get-page-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
    showModel <- liftIO $ expectSetupRight dbResult

    -- maybePage = Nothing should default to page 1
    result <- runExceptT $ action (unsafeAuthorizedShow showModel) (Nothing :: Maybe PageNumber)

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> pageNumber (blvPage vd) `shouldBe` 1
