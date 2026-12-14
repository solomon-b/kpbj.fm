{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Delete.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Delete.Handler (action)
import App.Handler.Combinators (unsafeAuthorizedShow)
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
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
import Test.Database.Helpers (addTestShowHost, insertTestShowBlogPost, insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (bracketAppM)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

--------------------------------------------------------------------------------

-- | The handler checks access to the show with
-- 'App.Handler.Combinators.authorizeShow' before 'action' runs.
spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.Id.Delete.Handler" $ do
      describe "action" $ do
        it "deletes a show blog post" test_deletesShowBlogPost
        it "refuses a post of another show" test_refusesPostOfOtherShow

--------------------------------------------------------------------------------

-- | The post is no longer retrievable from the DB after the delete.
test_deletesShowBlogPost :: TestDBConfig -> IO ()
test_deletesShowBlogPost cfg = do
  userInsert <- mkUserInsert "blog-delete-admin" UserMetadata.Admin

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Delete Show" (Slug "blog-delete-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          addTestShowHost showId userModel.mId
          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = showId,
                    ShowBlogPosts.sbpiTitle = "Post To Delete",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Post To Delete",
                    ShowBlogPosts.sbpiContent = "This will be deleted.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Published
                  }
          postId <- insertTestShowBlogPost postInsert
          showModel <- TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure
          pure (showModel, postId)
    (showModel, postId) <- liftIO $ expectSetupRight dbResult

    -- Delete the post
    deleteResult <- runExceptT $ action (unsafeAuthorizedShow showModel) postId

    liftIO $ case deleteResult of
      Left err -> expectationFailure $ "Expected delete to succeed but got: " <> show err
      Right () -> pure ()

    -- Verify the post is no longer in the DB
    fetchResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ShowBlogPosts.getShowBlogPostById showModel.id postId)

    liftIO $ case fetchResult of
      Left err -> expectationFailure $ "DB fetch after delete failed: " <> show err
      Right mPost -> mPost `shouldBe` Nothing

-- | A post of another show is not found, and the delete leaves it in place.
test_refusesPostOfOtherShow :: TestDBConfig -> IO ()
test_refusesPostOfOtherShow cfg = do
  userInsert <- mkUserInsert "blog-delete-other-show" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let morningGloryInsert = Shows.Insert "Morning Glory" (Slug "blog-delete-morning-glory") Nothing Nothing Shows.Active
              nightShiftInsert = Shows.Insert "Night Shift" (Slug "blog-delete-night-shift") Nothing Nothing Shows.Active
          (morningGloryId, _) <- insertTestShowWithSchedule morningGloryInsert defaultScheduleInsert
          (nightShiftId, _) <- insertTestShowWithSchedule nightShiftInsert defaultScheduleInsert
          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = nightShiftId,
                    ShowBlogPosts.sbpiTitle = "Night Shift Post",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Night Shift Post",
                    ShowBlogPosts.sbpiContent = "This post stays.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Published
                  }
          postId <- insertTestShowBlogPost postInsert
          morningGlory <- TRX.statement () (Shows.getShowById morningGloryId) >>= maybe (error "show not found") pure
          pure (morningGlory, nightShiftId, postId)
    (morningGlory, nightShiftId, postId) <- liftIO $ expectSetupRight dbResult

    deleteResult <- runExceptT $ action (unsafeAuthorizedShow morningGlory) postId

    liftIO $ case deleteResult of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right () -> expectationFailure "Expected Left NotFound but got Right"

    fetchResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ShowBlogPosts.getShowBlogPostById nightShiftId postId)

    liftIO $ case fetchResult of
      Left err -> expectationFailure $ "DB fetch after delete failed: " <> show err
      Right mPost -> fmap (.id) mPost `shouldBe` Just postId
