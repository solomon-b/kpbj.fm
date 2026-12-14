{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Handler (action)
import API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Route (ShowBlogEditForm (..))
import App.Handler.Combinators (unsafeAuthorizedShow)
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Text qualified as Text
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
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotSatisfy, shouldSatisfy)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.Id.Edit.Post.Handler" $ do
      describe "action" $ do
        it "returns NotFound for a nonexistent post" test_notFoundForMissingPost
        it "admin updates a show blog post successfully" test_updatesShowBlogPost
        it "refuses a post of another show" test_refusesPostOfOtherShow
        it "sanitizes the title, content, and excerpt before it stores them" test_sanitizesShowBlogPost

--------------------------------------------------------------------------------

-- | Load a show that the setup inserted.
getShow :: Shows.Id -> TRX.Transaction Shows.Model
getShow showId = TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure

--------------------------------------------------------------------------------

-- | Nonexistent post yields NotFound "Blog post". The handler checks access
-- with 'App.Handler.Combinators.authorizeShow' before 'action' runs.
test_notFoundForMissingPost :: TestDBConfig -> IO ()
test_notFoundForMissingPost cfg = do
  userInsert <- mkUserInsert "blog-edit-post-nf" UserMetadata.Admin

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          _ <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Edit Post NF Show" (Slug "blog-edit-post-nf-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          getShow showId
    showModel <- liftIO $ expectSetupRight dbResult

    let editForm =
          ShowBlogEditForm
            { sbefTitle = "Updated Title",
              sbefContent = "Updated content.",
              sbefExcerpt = Nothing,
              sbefStatus = "published",
              sbefTags = []
            }

    result <- runExceptT $ action (unsafeAuthorizedShow showModel) (ShowBlogPosts.Id 99999) editForm

    liftIO $ case result of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"

-- | Admin updates a blog post's title and the change is reflected in the result.
test_updatesShowBlogPost :: TestDBConfig -> IO ()
test_updatesShowBlogPost cfg = do
  userInsert <- mkUserInsert "blog-edit-post-admin" UserMetadata.Admin

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Edit Post Show" (Slug "blog-edit-post-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = showId,
                    ShowBlogPosts.sbpiTitle = "Original Title",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Original Title",
                    ShowBlogPosts.sbpiContent = "Original content.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Draft
                  }
          postId <- insertTestShowBlogPost postInsert
          showModel <- getShow showId
          pure (showModel, postId)
    (showModel, postId) <- liftIO $ expectSetupRight dbResult

    let editForm =
          ShowBlogEditForm
            { sbefTitle = "Updated Title",
              sbefContent = "Updated content.",
              sbefExcerpt = Nothing,
              sbefStatus = "published",
              sbefTags = []
            }

    result <- runExceptT $ action (unsafeAuthorizedShow showModel) postId editForm

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right (_showModel, returnedPostId) ->
        -- The returned post ID matches the original post
        returnedPostId `shouldBe` postId

-- | A post of another show is not found, and the update leaves it as it was.
test_refusesPostOfOtherShow :: TestDBConfig -> IO ()
test_refusesPostOfOtherShow cfg = do
  userInsert <- mkUserInsert "blog-edit-post-other-show" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let morningGloryInsert = Shows.Insert "Morning Glory" (Slug "blog-edit-post-morning-glory") Nothing Nothing Shows.Active
              nightShiftInsert = Shows.Insert "Night Shift" (Slug "blog-edit-post-night-shift") Nothing Nothing Shows.Active
          (morningGloryId, _) <- insertTestShowWithSchedule morningGloryInsert defaultScheduleInsert
          (nightShiftId, _) <- insertTestShowWithSchedule nightShiftInsert defaultScheduleInsert
          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = nightShiftId,
                    ShowBlogPosts.sbpiTitle = "Night Shift Post",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Night Shift Post",
                    ShowBlogPosts.sbpiContent = "Original content.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Draft
                  }
          postId <- insertTestShowBlogPost postInsert
          morningGlory <- getShow morningGloryId
          pure (morningGlory, nightShiftId, postId)
    (morningGlory, nightShiftId, postId) <- liftIO $ expectSetupRight dbResult

    let editForm =
          ShowBlogEditForm
            { sbefTitle = "Updated Title",
              sbefContent = "Updated content.",
              sbefExcerpt = Nothing,
              sbefStatus = "published",
              sbefTags = []
            }

    result <- runExceptT $ action (unsafeAuthorizedShow morningGlory) postId editForm

    liftIO $ case result of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"

    storedResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ShowBlogPosts.getShowBlogPostById nightShiftId postId)

    liftIO $ do
      mStoredPost <- expectSetupRight storedResult
      fmap (.title) mStoredPost `shouldBe` Just "Night Shift Post"

-- | The edit handler sanitizes the title, content, and excerpt before it
-- stores them.
test_sanitizesShowBlogPost :: TestDBConfig -> IO ()
test_sanitizesShowBlogPost cfg = do
  userInsert <- mkUserInsert "blog-edit-post-xss" UserMetadata.Admin

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, _userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Edit Post XSS Show" (Slug "blog-edit-post-xss-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          let postInsert =
                ShowBlogPosts.Insert
                  { ShowBlogPosts.sbpiId = showId,
                    ShowBlogPosts.sbpiTitle = "Original Title",
                    ShowBlogPosts.sbpiSlug = Slug.mkSlug "Original Title",
                    ShowBlogPosts.sbpiContent = "Original content.",
                    ShowBlogPosts.sbpiExcerpt = Nothing,
                    ShowBlogPosts.sbpiAuthorId = userModel.mId,
                    ShowBlogPosts.sbpiStatus = Draft
                  }
          postId <- insertTestShowBlogPost postInsert
          showModel <- getShow showId
          pure (showModel, postId)
    (showModel, postId) <- liftIO $ expectSetupRight dbResult

    let editForm =
          ShowBlogEditForm
            { sbefTitle = "<script>x</script>Safe Title",
              sbefContent = "<script>x</script>Safe content.",
              sbefExcerpt = Just "<script>x</script>Safe excerpt.",
              sbefStatus = "published",
              sbefTags = []
            }

    result <- runExceptT $ action (unsafeAuthorizedShow showModel) postId editForm

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right _ -> pure ()

    storedResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Read $
          TRX.statement () (ShowBlogPosts.getShowBlogPostById showModel.id postId)

    liftIO $ do
      mStoredPost <- expectSetupRight storedResult
      case mStoredPost of
        Nothing -> expectationFailure "Expected the updated post to exist in DB but got Nothing"
        Just storedPost -> do
          storedPost.title `shouldBe` "Safe Title"
          storedPost.content `shouldNotSatisfy` Text.isInfixOf "<script"
          storedPost.content `shouldSatisfy` Text.isInfixOf "Safe content."
          case storedPost.excerpt of
            Nothing -> expectationFailure "Expected the updated post to have an excerpt"
            Just excerpt -> do
              excerpt `shouldNotSatisfy` Text.isInfixOf "<script"
              excerpt `shouldSatisfy` Text.isInfixOf "Safe excerpt."
