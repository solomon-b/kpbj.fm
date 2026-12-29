-- | Tests for the page of a paginated list.
module Domain.Types.PageSpec where

--------------------------------------------------------------------------------

import Data.Int (Int64)
import Data.Maybe (isJust)
import Domain.Types.Limit (Limit (..))
import Domain.Types.Offset (Offset (..))
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber (..))
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  describe "Domain.Types.Page" $ do
    describe "pageWindow" $ do
      it "starts the first page at the first row" $
        pageWindow 12 1 `shouldBe` (13, 0)

      it "prop: asks for one row more than the page size, after the rows of the earlier pages" $ hedgehog $ do
        size <- forAll genSize
        number <- forAll genNumber
        pageWindow (Limit size) (PageNumber number) === (Limit (size + 1), Offset ((number - 1) * size))

    describe "paginate" $ do
      it "prop: keeps the rows up to the page size, in order" $ hedgehog $ do
        size <- forAll genSize
        number <- forAll genNumber
        rows <- forAll genRows
        pageItems (paginate (Limit size) (PageNumber number) rows) === take (fromIntegral size) rows

      it "prop: has a next page exactly when the rows exceed the page size" $ hedgehog $ do
        size <- forAll genSize
        number <- forAll genNumber
        rows <- forAll genRows
        let page = paginate (Limit size) (PageNumber number) rows
        isJust (pageNext page) === (length rows > fromIntegral size)

      it "prop: numbers the next page one after the current page" $ hedgehog $ do
        size <- forAll genSize
        number <- forAll genNumber
        rows <- forAll genRows
        let page = paginate (Limit size) (PageNumber number) rows
        pageNumber page === PageNumber number
        maybe (pure ()) (=== PageNumber (number + 1)) (pageNext page)

    it "prop: fmap changes the items and keeps the page numbers" $ hedgehog $ do
      size <- forAll genSize
      number <- forAll genNumber
      rows <- forAll genRows
      let page = paginate (Limit size) (PageNumber number) rows
      fmap (+ 1) page === page {pageItems = map (+ 1) (pageItems page)}

--------------------------------------------------------------------------------

genSize :: Gen Int64
genSize = Gen.int64 (Range.linear 1 20)

genNumber :: Gen Int64
genNumber = Gen.int64 (Range.linear 1 50)

-- | Rows of a query. The length goes past the largest page size.
genRows :: Gen [Int]
genRows = Gen.list (Range.linear 0 30) (Gen.int (Range.linear 0 100))
