{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Handler (BlogEditViewData (..), action)
import App.Handler.Combinators (unsafeAuthorizedShow)
import App.Handler.Error (HandlerError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Text (Text)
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

spec :: Spec
spec =
  withTestDB $
    describe "API.Dashboard.Shows.Slug.Blog.Id.Edit.Get.Handler" $ do
      describe "action" $ do
        it "returns NotFound for a nonexistent post ID" test_notFoundForMissingPost
        it "returns the edit form data for a post of the show" test_returnsEditFormData
        it "refuses a post of another show" test_refusesPostOfOtherShow

--------------------------------------------------------------------------------

-- | Insert a show and load it.
insertShow :: Text -> TRX.Transaction Shows.Model
insertShow slugText = do
  let showInsert = Shows.Insert slugText (Slug slugText) Nothing Nothing Shows.Active
  (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
  TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure

-- | A draft post of the show by the given author.
postInsert :: Shows.Id -> User.Id -> ShowBlogPosts.Insert
postInsert showId authorId =
  ShowBlogPosts.Insert
    { ShowBlogPosts.sbpiId = showId,
      ShowBlogPosts.sbpiTitle = "Edit Form Post",
      ShowBlogPosts.sbpiSlug = Slug.mkSlug "Edit Form Post",
      ShowBlogPosts.sbpiContent = "Content to edit.",
      ShowBlogPosts.sbpiExcerpt = Nothing,
      ShowBlogPosts.sbpiAuthorId = authorId,
      ShowBlogPosts.sbpiStatus = Draft
    }

--------------------------------------------------------------------------------

-- | Nonexistent post ID yields NotFound "Blog post". The handler checks
-- access with 'App.Handler.Combinators.authorizeShow' before 'action' runs.
test_notFoundForMissingPost :: TestDBConfig -> IO ()
test_notFoundForMissingPost cfg = do
  userInsert <- mkUserInsert "blog-edit-get-nf" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (_userModel, userMetaModel) <- setupUserModels userInsert
          showModel <- insertShow "blog-edit-get-nf-show"
          pure (userMetaModel, showModel)
    (userMetaModel, showModel) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) (ShowBlogPosts.Id 99999)

    liftIO $ case result of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"

-- | The action returns the post and the show for a post of the show.
test_returnsEditFormData :: TestDBConfig -> IO ()
test_returnsEditFormData cfg = do
  userInsert <- mkUserInsert "blog-edit-get-host" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, userMetaModel) <- setupUserModels userInsert
          showModel <- insertShow "blog-edit-get-show"
          postId <- insertTestShowBlogPost (postInsert showModel.id userModel.mId)
          pure (userMetaModel, showModel, postId)
    (userMetaModel, showModel, postId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) postId

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        ShowBlogPosts.id (bevBlogPost vd) `shouldBe` postId
        Shows.id (bevShowModel vd) `shouldBe` Shows.id showModel

-- | A host names their own show in the URL, with the post of another show.
-- The post does not belong to the show in the URL, so the action does not
-- find it.
test_refusesPostOfOtherShow :: TestDBConfig -> IO ()
test_refusesPostOfOtherShow cfg = do
  userInsert <- mkUserInsert "blog-edit-get-other-show" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, userMetaModel) <- setupUserModels userInsert
          ownShow <- insertShow "blog-edit-get-own-show"
          otherShow <- insertShow "blog-edit-get-other-show"
          postId <- insertTestShowBlogPost (postInsert otherShow.id userModel.mId)
          pure (userMetaModel, ownShow, postId)
    (userMetaModel, ownShow, postId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow ownShow) postId

    liftIO $ case result of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"
