-- | Fragment template for infinite scroll append responses.
--
-- Renders only the new rows and the sentinel or end indicator, without the
-- page wrapper. Used when HTMX appends content.
module API.Dashboard.Notifications.Get.Templates.ItemsFragment
  ( renderItemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Templates.Page (pageUrl, renderRow)
import Component.Table (renderTableFragment)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Notifications (Item)
import Lucid qualified

--------------------------------------------------------------------------------

-- | Render the rows and the sentinel for an infinite scroll append.
renderItemsFragment ::
  -- | Unread only
  Bool ->
  -- | The notifications on the page
  [Item] ->
  -- | The cursor of the next page, if another page exists
  Maybe Notifications.Id ->
  Lucid.Html ()
renderItemsFragment unreadOnly items next =
  renderTableFragment
    5
    "#notifications-table-body"
    (pageUrl unreadOnly <$> next)
    (mapM_ renderRow items)
