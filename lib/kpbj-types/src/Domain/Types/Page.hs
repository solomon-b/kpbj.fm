{-# LANGUAGE DeriveTraversable #-}

-- | One page of a paginated list.
module Domain.Types.Page
  ( Page (..),
    pageWindow,
    paginate,
  )
where

--------------------------------------------------------------------------------

import Data.Coerce (coerce)
import Data.Int (Int64)
import Domain.Types.Limit (Limit (..))
import Domain.Types.Offset (Offset (..))
import Domain.Types.PageNumber (PageNumber (..))

--------------------------------------------------------------------------------

-- | One page of a list. 'pageNext' is the number of the next page, when the
-- list has more items after this page.
data Page a = Page
  { pageNumber :: PageNumber,
    pageItems :: [a],
    pageNext :: Maybe PageNumber
  }
  deriving stock (Show, Eq, Functor, Foldable, Traversable)

-- | The limit and the offset of the query for one page.
--
-- The limit is one more than the page size. 'paginate' reads the extra row to
-- learn if a next page exists.
--
-- >>> pageWindow 12 3
-- (Limit 13,Offset 24)
pageWindow ::
  -- | The page size
  Limit ->
  PageNumber ->
  (Limit, Offset)
pageWindow limit number = (limit + 1, Offset ((coerce number - 1) * size))
  where
    size :: Int64
    size = coerce limit

-- | Build a page from the rows of a 'pageWindow' query.
--
-- >>> paginate 2 1 "abc"
-- Page {pageNumber = PageNumber 1, pageItems = "ab", pageNext = Just (PageNumber 2)}
paginate ::
  -- | The page size
  Limit ->
  PageNumber ->
  -- | The rows of the query, at most one more than the page size
  [a] ->
  Page a
paginate limit number rows =
  Page
    { pageNumber = number,
      pageItems = items,
      pageNext = if null rest then Nothing else Just (number + 1)
    }
  where
    (items, rest) = splitAt (fromIntegral limit) rows
