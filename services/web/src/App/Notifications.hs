{-# LANGUAGE QuasiQuotes #-}

-- | What the web service knows about a notification, beyond its stored data.
--
-- The database stores the data of an event. This module holds these parts:
--
--   * 'render' turns a notification into the text that the dashboard shows.
--   * 'destination' gives the page that a notification links to.
--   * 'hasNotifications' tells if a user gets notifications.
--   * 'changedEvent' is the name of the HTMX event that a route sends when it
--     changes a notification.
module App.Notifications
  ( Rendered (..),
    render,
    destination,
    changedEvent,
    hasNotifications,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardShowEpisodesLinks)
import API.Types (DashboardShowEpisodesRoutes (..))
import App.Auth.Roles (effectiveRole)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, TimeOfDay, defaultTimeLocale, formatTime)
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications
  ( EpisodeMissingData (..),
    HostAssignedData (..),
    Notification (..),
    StaffMessageData (..),
  )
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | The text of a notification.
data Rendered = Rendered
  { title :: Text,
    body :: Text,
    -- | The place that the notification comes from
    source :: Text
  }
  deriving stock (Eq, Show)

-- | Turn a notification into text.
render :: Notification -> Rendered
render = \case
  HostAssigned payload ->
    Rendered
      { title = [i|You are now a host of #{hadShowTitle payload}|],
        body = case hadTimeslot payload of
          Just timeslot -> [i|Your timeslot is #{timeslot}.|]
          Nothing -> "Your timeslot is not set.",
        source = "Shows"
      }
  EpisodeMissing payload ->
    Rendered
      { title =
          [i|#{emdShowTitle payload} has no episode for #{formatDate (emdShowDate payload)}|],
        body =
          [i|The show airs at #{formatClock (emdStartTime payload)}. Upload the episode.|],
        source = "Episodes"
      }
  StaffMessage payload ->
    Rendered
      { title = smdTitle payload,
        body = smdBody payload,
        source = "Station staff"
      }

-- | The page that a notification links to, if it has one.
destination :: Notification -> Maybe Links.Link
destination = \case
  HostAssigned payload -> Just (episodesPage (hadShowSlug payload))
  EpisodeMissing payload -> Just (episodesPage (emdShowSlug payload))
  StaffMessage _ -> Nothing
  where
    episodesPage slug = dashboardShowEpisodesLinks.list slug Nothing

-- | The HTMX event in the @HX-Trigger@ header of each route that can change
-- the state of a notification.
--
-- The route sends the header with each answer, also with an error answer.
-- The notification link in the top bar listens for the event and loads the
-- status again. After an error, the status shows the state as it is.
changedEvent :: Text
changedEvent = "notifications-changed"

-- | Does the user get notifications? A user whose effective role is below
-- @Host@ gets none. This includes a suspended user.
--
-- The dashboard frame and the status route both use this rule.
hasNotifications :: UserMetadata.Model -> Bool
hasNotifications userMeta = effectiveRole userMeta >= UserMetadata.Host

--------------------------------------------------------------------------------

-- | A date such as "Friday, January 8".
formatDate :: Day -> Text
formatDate = Text.pack . formatTime defaultTimeLocale "%A, %B %-d"

-- | A time such as "8:00 PM".
formatClock :: TimeOfDay -> Text
formatClock = Text.pack . formatTime defaultTimeLocale "%-I:%M %p"
