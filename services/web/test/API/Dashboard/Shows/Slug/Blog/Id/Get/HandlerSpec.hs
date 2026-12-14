{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Shows.Slug.Blog.Id.Get.HandlerSpec where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Blog.Id.Get.Handler (BlogDetailViewData (..), action)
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
    describe "API.Dashboard.Shows.Slug.Blog.Id.Get.Handler" $ do
      describe "action" $ do
        it "returns a post of the show" test_returnsPostOfShow
        it "refuses a post of another show" test_refusesPostOfOtherShow

--------------------------------------------------------------------------------

-- | A published post with the given title.
postInsert :: Shows.Id -> User.Id -> Text -> ShowBlogPosts.Insert
postInsert showId authorId title =
  ShowBlogPosts.Insert
    { ShowBlogPosts.sbpiId = showId,
      ShowBlogPosts.sbpiTitle = title,
      ShowBlogPosts.sbpiSlug = Slug.mkSlug title,
      ShowBlogPosts.sbpiContent = "Content.",
      ShowBlogPosts.sbpiExcerpt = Nothing,
      ShowBlogPosts.sbpiAuthorId = authorId,
      ShowBlogPosts.sbpiStatus = Published
    }

-- | Load a show that the setup inserted.
getShow :: Shows.Id -> TRX.Transaction Shows.Model
getShow showId = TRX.statement () (Shows.getShowById showId) >>= maybe (error "show not found") pure

--------------------------------------------------------------------------------

-- | The action returns the post when it belongs to the show. The handler
-- checks access with 'App.Handler.Combinators.authorizeShow' before 'action'
-- runs.
test_returnsPostOfShow :: TestDBConfig -> IO ()
test_returnsPostOfShow cfg = do
  userInsert <- mkUserInsert "blog-slug-get-host" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, userMetaModel) <- setupUserModels userInsert
          let showInsert = Shows.Insert "Blog Slug Get Host Show" (Slug "blog-slug-get-host-show") Nothing Nothing Shows.Active
          (showId, _) <- insertTestShowWithSchedule showInsert defaultScheduleInsert
          postId <- insertTestShowBlogPost (postInsert showId userModel.mId "Host Detail Post")
          showModel <- getShow showId
          pure (userMetaModel, showModel, postId)
    (userMetaModel, showModel, postId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow showModel) postId

    liftIO $ case result of
      Left err -> expectationFailure $ "Expected Right but got Left: " <> show err
      Right vd -> do
        Shows.id (bdvShowModel vd) `shouldBe` Shows.id showModel
        ShowBlogPosts.id (bdvBlogPost vd) `shouldBe` postId

-- | A host of "Morning Glory" names their own show in the URL, with the post
-- of "Night Shift". The post does not belong to the show in the URL, so the
-- action does not find it.
test_refusesPostOfOtherShow :: TestDBConfig -> IO ()
test_refusesPostOfOtherShow cfg = do
  userInsert <- mkUserInsert "blog-slug-get-other-show" UserMetadata.Host

  bracketAppM cfg $ do
    dbResult <-
      runDB $
        TRX.transaction TRX.ReadCommitted TRX.Write $ do
          (userModel, userMetaModel) <- setupUserModels userInsert
          let morningGloryInsert = Shows.Insert "Morning Glory" (Slug "blog-slug-get-morning-glory") Nothing Nothing Shows.Active
              nightShiftInsert = Shows.Insert "Night Shift" (Slug "blog-slug-get-night-shift") Nothing Nothing Shows.Active
          (morningGloryId, _) <- insertTestShowWithSchedule morningGloryInsert defaultScheduleInsert
          (nightShiftId, _) <- insertTestShowWithSchedule nightShiftInsert defaultScheduleInsert
          postId <- insertTestShowBlogPost (postInsert nightShiftId userModel.mId "Night Shift Post")
          morningGlory <- getShow morningGloryId
          pure (userMetaModel, morningGlory, postId)
    (userMetaModel, morningGlory, postId) <- liftIO $ expectSetupRight dbResult

    result <- runExceptT $ action userMetaModel (unsafeAuthorizedShow morningGlory) postId

    liftIO $ case result of
      Left (NotFound resource) -> resource `shouldBe` "Blog post"
      Left err -> expectationFailure $ "Expected NotFound \"Blog post\" but got: " <> show err
      Right _ -> expectationFailure "Expected Left NotFound but got Right"
