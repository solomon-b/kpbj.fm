{-# LANGUAGE QuasiQuotes #-}

-- | The Tailwind CDN config that every frame uses.
--
-- The config sets class-based dark mode, the monospace font stack, and the
-- safelist. In Firefox, the CDN does not write the rule for a class that
-- first appears in an HTMX swap. The safelist makes the CDN always write
-- those classes.
--
-- A component whose classes can first appear in an HTMX swap gives its own
-- @safelist@, and 'safelist' here adds it.
module Component.Tailwind
  ( safelist,
    configScript,
  )
where

--------------------------------------------------------------------------------

import Component.Badge qualified as Badge
import Component.Banner qualified as Banner
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.Choice qualified as Choice
import Component.Column qualified as Column
import Component.Field qualified as Field
import Component.Input qualified as Input
import Component.Modal qualified as Modal
import Component.TopBar qualified as TopBar
import Data.Aeson.Text (encodeToLazyText)
import Data.List (nub)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Lazy qualified as LText
import Lucid qualified

--------------------------------------------------------------------------------

-- | The classes that the Tailwind CDN always writes.
--
-- It holds every class of the buttons, the form controls, the badges, the
-- cards, the modals, the top bar parts, and the content column, the color classes of the banners, and the classes
-- of other elements that showed the problem. It also holds page classes that
-- no component gives:
--
-- * The classes that place the remove button on an image thumbnail.
-- * The classes of the unread marker and its cell in the notification inbox.
-- * The title weight, the title hover, and the empty state text size of the
--   notification inbox.
-- * The hover color of the notification link in the dashboard top bar. The
--   status route sends that link in an HTMX swap.
safelist :: [Text]
safelist =
  nub $
    Button.safelist
      <> Field.safelist
      <> Input.safelist
      <> Choice.safelist
      <> Badge.safelist
      <> Banner.safelist
      <> Card.safelist
      <> Modal.safelist
      <> TopBar.safelist
      <> Column.safelist
      <> ["max-h-64", "absolute", "top-1", "right-1"]
      <> ["inline-block", "w-2", "h-2", "w-4"]
      <> ["font-normal", "hover:underline", "text-xl"]
      <> ["hover:text-[var(--theme-fg)]"]

-- | The @script@ element that sets @tailwind.config@.
configScript :: Lucid.Html ()
configScript =
  Lucid.script_ [] ([i|tailwind.config = { darkMode: 'class', safelist: #{safelistJson}, theme: { fontFamily: { sans: ['ui-monospace', 'SFMono-Regular', 'Menlo', 'Monaco', 'Consolas', 'Liberation Mono', 'Courier New', 'monospace'], mono: ['ui-monospace', 'SFMono-Regular', 'Menlo', 'Monaco', 'Consolas', 'Liberation Mono', 'Courier New', 'monospace'] } } }|] :: Text)
  where
    safelistJson :: Text
    safelistJson = LText.toStrict (encodeToLazyText safelist)
