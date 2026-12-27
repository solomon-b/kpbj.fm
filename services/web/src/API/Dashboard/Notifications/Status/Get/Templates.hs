{-# LANGUAGE OverloadedRecordDot #-}

-- | The answer of the status route: the notification link and the floats.
module API.Dashboard.Notifications.Status.Get.Templates
  ( Status (..),
    template,
    linkContent,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import App.Notifications (Rendered (..), render)
import Component.Banner qualified as Banner
import Component.DashboardFrame (linkContent)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.Int (Int64)
import Data.Text (Text)
import Effects.Notifications (Item (..))
import Lucid qualified
import Lucid.HTMX (hxSwapOob_)

--------------------------------------------------------------------------------

-- | The state of the top bar link and the floats.
--
-- "API.Dashboard.Notifications.Status.Get.Handler" builds it and exports it.
-- It is here so that the handler can import 'template'.
data Status = Status
  { -- | The number of unread notifications
    sUnread :: Int64,
    -- | The newest notifications that have no @closed_at@, newest first
    sFloats :: [Item],
    -- | The number of notifications that have no @closed_at@ and no float
    sMore :: Int64
  }
  deriving stock (Eq, Show)

-- | The answer of the status route.
--
-- The link content goes into the wrapper in the top bar, which made the
-- request. The floats go out of band into the floats element, and they
-- replace all of its content. Each answer thus holds the full set of floats.
--
-- The answer has no element with the trigger @load@. HTMX would fire such a
-- trigger again after the swap.
template :: Status -> Lucid.Html ()
template status = do
  linkContent (sUnread status)
  Lucid.div_ [Lucid.id_ Banner.floatSlotId, hxSwapOob_ "innerHTML"] $ do
    traverse_ renderFloat (sFloats status)
    when (sMore status > 0) $
      Banner.floatMoreLine (fromIntegral (sMore status)) inboxUrl

-- | The float of one notification.
renderFloat :: Item -> Lucid.Html ()
renderFloat item =
  Banner.floatItem rendered.title rendered.body openUrl closeUrl
  where
    rendered :: Rendered
    rendered = render (itemNotification item)

    openUrl :: Text
    openUrl = rootLink (dashboardNotificationsLinks.open (itemId item))

    closeUrl :: Text
    closeUrl = rootLink (dashboardNotificationsLinks.close (itemId item))

-- | The URL of the inbox, with no filter and no page.
inboxUrl :: Text
inboxUrl = rootLink (dashboardNotificationsLinks.list False Nothing)
