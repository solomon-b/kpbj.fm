-- | The badge for a playout source type, such as @episode@ or @psa@.
--
-- The playback history and the day timeline both show it.
module Component.SourceTypeBadge
  ( sourceTypeBadge,
  )
where

--------------------------------------------------------------------------------

import Component.Badge (Shape (..), Tone (..))
import Component.Badge qualified as Badge
import Data.Text (Text)
import Lucid qualified

--------------------------------------------------------------------------------

-- | The badge of a source type: a compact badge, as the other status badges
-- of the dashboard tables are. The label is a name that a person reads, such
-- as "Station ID" for @station_id@. A source type with no name here shows as
-- it is.
sourceTypeBadge :: Text -> Lucid.Html ()
sourceTypeBadge sourceType =
  Badge.badge Compact tone (Lucid.toHtml label)
  where
    tone :: Tone
    label :: Text
    (tone, label) = case sourceType of
      "episode" -> (Success, "Episode")
      "rerun" -> (Plain, "Rerun")
      "ephemeral" -> (Info, "Ephemeral")
      "station_id" -> (Warning, "Station ID")
      "psa" -> (Warning, "PSA")
      "underwriting" -> (Warning, "Underwriting")
      "announcement" -> (Warning, "Announcement")
      "show_promo" -> (Warning, "Show Promo")
      "filler" -> (Muted, "Filler")
      "live_dj" -> (Inverse, "Live DJ")
      other -> (Inverse, other)
