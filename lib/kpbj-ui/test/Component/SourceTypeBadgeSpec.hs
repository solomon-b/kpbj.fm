-- | Render tests for the playout source type badge.
module Component.SourceTypeBadgeSpec (spec) where

--------------------------------------------------------------------------------

import Component.Badge (Shape (..), Tone (..))
import Component.Badge qualified as Badge
import Component.SourceTypeBadge (sourceTypeBadge)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text.Lazy qualified as LText
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.SourceTypeBadge" $
  for_ cases $ \(sourceType, tone, label) ->
    it ("renders " <> show sourceType <> " as a compact badge with the label " <> show label) $
      render (sourceTypeBadge sourceType) `shouldBe` render (Badge.badge Compact tone (Lucid.toHtml label))

--------------------------------------------------------------------------------

-- | A source type, the tone of its badge, and the label that a person reads.
cases :: [(Text, Tone, Text)]
cases =
  [ ("episode", Success, "Episode"),
    ("rerun", Plain, "Rerun"),
    ("ephemeral", Info, "Ephemeral"),
    ("station_id", Warning, "Station ID"),
    ("psa", Warning, "PSA"),
    ("underwriting", Warning, "Underwriting"),
    ("announcement", Warning, "Announcement"),
    ("show_promo", Warning, "Show Promo"),
    ("filler", Muted, "Filler"),
    ("live_dj", Inverse, "Live DJ"),
    -- A source type with no label of its own shows as it is.
    ("something_new", Inverse, "something_new")
  ]

render :: Lucid.Html () -> Text
render = LText.toStrict . Lucid.renderText
