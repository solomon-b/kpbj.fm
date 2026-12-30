{-# LANGUAGE QuasiQuotes #-}

-- | The detail page of a notification.
module API.Dashboard.Notifications.Id.Get.Templates
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Templates.Page (formatTimestamp)
import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import App.Notifications (Rendered (..), render)
import Component.Card qualified as Card
import Component.TopBar qualified as TopBar
import Data.String.Interpolate (i)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Effects.Notifications (Item (..), Notification (..), StaffMessageData (..))
import Lucid qualified

--------------------------------------------------------------------------------

-- | The detail page: the title, the sender and the time, and the full body
-- with its line breaks, in one card.
template :: Item -> Dashboard.Page
template item =
  Dashboard.narrow . Dashboard.page (Dashboard.TopBar mempty allButton) $
    Card.card Card.Detail [] $ do
      Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2, "break-words"]] $
        Lucid.toHtml rendered.title
      Lucid.p_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb4]] $
        Lucid.toHtml ([i|#{sender} • #{formatTimestamp (itemCreatedAt item)}|] :: Text)
      Lucid.div_ [class_ $ base [Tokens.textBase, "break-words", "whitespace-pre-wrap"]] $
        Lucid.toHtml rendered.body
  where
    rendered :: Rendered
    rendered = render (itemNotification item)

    -- A staff message names the person who sent it. Another kind names
    -- its source.
    sender :: Text
    sender = case itemNotification item of
      StaffMessage payload -> smdSenderName payload
      HostAssigned _ -> rendered.source
      EpisodeMissing _ -> rendered.source

-- | The button that opens the inbox.
allButton :: Lucid.Html ()
allButton =
  TopBar.button (rootLink (dashboardNotificationsLinks.list False Nothing)) "All Notifications"
