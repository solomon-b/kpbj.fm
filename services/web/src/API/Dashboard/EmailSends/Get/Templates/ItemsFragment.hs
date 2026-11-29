-- | Fragment template for infinite scroll append responses.
--
-- Renders only the new rows and the sentinel or end indicator, without the
-- page wrapper. Used when HTMX appends content.
module API.Dashboard.EmailSends.Get.Templates.ItemsFragment
  ( renderItemsFragment,
    renderRow,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.EmailSends.Get.Templates.Page (Filters, pageUrl, renderRow)
import Component.Table (renderTableFragment)
import Data.Int (Int64)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Lucid qualified

--------------------------------------------------------------------------------

-- | Render the rows and the sentinel for an infinite scroll append.
renderItemsFragment ::
  -- | Sends on the page
  [EmailSends.Model] ->
  -- | Current page number
  Int64 ->
  -- | Whether another page exists
  Bool ->
  -- | Current filters
  Filters ->
  Lucid.Html ()
renderItemsFragment sends currentPage hasMore filters =
  renderTableFragment
    5
    "#email-sends-table-body"
    (if hasMore then Just (pageUrl filters (currentPage + 1)) else Nothing)
    (mapM_ renderRow sends)
