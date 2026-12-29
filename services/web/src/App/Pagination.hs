-- | The bridge from a domain 'Page' to the 'Pager' that the UI components read.
module App.Pagination
  ( pager,
    isAppendRequest,
  )
where

--------------------------------------------------------------------------------

import API.Links (rootLink)
import Component.Pager (Pager (..))
import Data.Coerce (coerce)
import Data.Text (Text)
import Domain.Types.HxRequest (HxRequest (..))
import Domain.Types.Page (Page (..))
import Domain.Types.PageNumber (PageNumber (..))
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Build the 'Pager' of a page from the link to one page of the list.
--
-- The link function is the one place where a list page writes its route and
-- its filters.
pager ::
  -- | The link to the page with the given number
  (PageNumber -> Links.Link) ->
  Page a ->
  Pager
pager link page =
  Pager
    { pagerNumber = coerce (pageNumber page),
      pagerPrev = if pageNumber page > 1 then Just (url (pageNumber page - 1)) else Nothing,
      pagerNext = url <$> pageNext page
    }
  where
    url :: PageNumber -> Text
    url = rootLink . link

-- | True for the scroll request of an infinite scroll list: an HTMX request
-- for a page after the first. The response to it is the items alone.
--
-- An HTMX request for the first page is a navigation, so it gets the frame.
isAppendRequest :: HxRequest -> PageNumber -> Bool
isAppendRequest hxRequest number = hxRequest == IsHxRequest && number > 1
