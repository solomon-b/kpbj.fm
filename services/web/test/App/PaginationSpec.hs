-- | Tests for the pagination helpers of the handlers.
module App.PaginationSpec where

--------------------------------------------------------------------------------

import App.Pagination (isAppendRequest)
import Domain.Types.HxRequest (HxRequest (..))
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec =
  describe "App.Pagination" $
    describe "isAppendRequest" $ do
      it "is true for an HTMX request for a page after the first" $
        isAppendRequest IsHxRequest 2 `shouldBe` True

      it "is false for an HTMX request for the first page, which is a navigation" $
        isAppendRequest IsHxRequest 1 `shouldBe` False

      it "is false for a plain request for a later page, which gets the frame" $
        isAppendRequest IsNotHxRequest 2 `shouldBe` False
