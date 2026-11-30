-- | The parts of the dashboard top bar.
--
-- A page builds the content of its top bar from these parts and from nothing
-- else. Every control has the same height, the same border, and the same
-- text size, and this module is the only place that sets them.
--
-- > import Component.TopBar qualified as TopBar
-- >
-- > TopBar.summary ["Mon 8pm", "42 episodes"]
-- >
-- > TopBar.filters usersUrl $ do
-- >   TopBar.search "q" "Search..." maybeQuery
-- >   TopBar.select "role" roleOptions
-- >
-- > TopBar.action newEpisodeUrl "New Episode"
--
-- A filter form has no submit button. It submits when a control changes and
-- when the user presses the Enter key in the search field.
module Component.TopBar
  ( -- * Summary
    summary,
    label,

    -- * Filters
    filters,
    search,
    Option (..),
    select,
    selectWith,
    checkbox,
    date,

    -- * Buttons
    button,
    buttonWith,
    action,
    actionWith,

    -- * Classes
    controlClasses,

    -- * Tailwind
    safelist,
  )
where

--------------------------------------------------------------------------------

import Component.Button ((&))
import Component.Button qualified as Button
import Data.Foldable (for_)
import Data.List (intersperse, nub)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Lucid qualified
import Lucid.Base qualified as LucidBase
import Lucid.HTMX

--------------------------------------------------------------------------------
-- Classes

-- | The box of every control in the top bar: the small size, the muted
-- border, and the page background.
controlClasses :: [Text]
controlClasses = ["px-2", "py-1", Tokens.textSm, "border", Tokens.borderMuted, Tokens.bgMain, Tokens.fgPrimary]

summaryClasses :: [Text]
summaryClasses = [Tokens.textSm, Tokens.fgMuted, "whitespace-nowrap"]

bulletClasses :: [Text]
bulletClasses = ["mx-2"]

labelClasses :: [Text]
labelClasses = [Tokens.textSm, Tokens.fontBold, Tokens.fgPrimary, "whitespace-nowrap"]

formClasses :: [Text]
formClasses = ["flex", "items-center", Tokens.gap3]

searchClasses :: [Text]
searchClasses = ["w-48"]

checkboxClasses :: [Text]
checkboxClasses = ["flex", "items-center", "gap-1", Tokens.textSm, Tokens.fgPrimary, "whitespace-nowrap"]

--------------------------------------------------------------------------------
-- Summary

-- | Summary text: small and muted, with a bullet between the items. No items
-- give no element.
summary :: [Lucid.Html ()] -> Lucid.Html ()
summary = \case
  [] -> mempty
  items ->
    Lucid.div_ [class_ $ base summaryClasses] $
      sequence_ (intersperse bullet (Lucid.span_ [] <$> items))
  where
    bullet :: Lucid.Html ()
    bullet = Lucid.span_ [class_ $ base bulletClasses] "•"

-- | Strong text, such as the day that a page shows.
label :: Lucid.Html () -> Lucid.Html ()
label = Lucid.span_ [class_ $ base labelClasses]

--------------------------------------------------------------------------------
-- Filters

-- | A filter form. It loads the URL with the values of its controls, swaps
-- the main content, and puts the new URL in the browser history.
--
-- It submits when a control changes, and when the user presses the Enter key.
filters ::
  -- | The URL of the page, with no filter parameters
  Text ->
  -- | The controls
  Lucid.Html () ->
  Lucid.Html ()
filters url =
  Lucid.form_
    [ hxGet_ url,
      hxTarget_ "#main-content",
      hxPushUrl_ "true",
      hxTrigger_ "change, submit",
      class_ $ base formClasses
    ]

-- | A search field.
search ::
  -- | Name of the query parameter
  Text ->
  -- | Placeholder
  Text ->
  -- | Current value
  Maybe Text ->
  Lucid.Html ()
search name placeholder value =
  Lucid.input_
    [ Lucid.type_ "search",
      Lucid.name_ name,
      Lucid.value_ (fromMaybe "" value),
      Lucid.placeholder_ placeholder,
      class_ $ base (controlClasses <> searchClasses)
    ]

-- | An option of a 'select'.
data Option = Option
  { optionValue :: Text,
    optionLabel :: Text,
    optionSelected :: Bool
  }
  deriving stock (Eq, Show)

-- | A select.
select ::
  -- | Name of the query parameter
  Text ->
  [Option] ->
  Lucid.Html ()
select name options =
  selectWith [Lucid.name_ name] $
    for_ options $ \(Option value text isSelected) ->
      Lucid.option_
        ([Lucid.value_ value] <> [Lucid.selected_ "selected" | isSelected])
        (Lucid.toHtml text)

-- | A select with the given attributes and option elements. Use it for a
-- select that is not a control of a filter form.
selectWith :: [Lucid.Attributes] -> Lucid.Html () -> Lucid.Html ()
selectWith attrs = Lucid.select_ (attrs <> [class_ $ base controlClasses])

-- | A checkbox with its label. A checked box sends the value @true@.
checkbox ::
  -- | Name of the query parameter
  Text ->
  -- | Label
  Text ->
  -- | Is it checked?
  Bool ->
  Lucid.Html ()
checkbox name text isChecked =
  Lucid.label_ [class_ $ base checkboxClasses] $ do
    Lucid.input_ ([Lucid.type_ "checkbox", Lucid.name_ name, Lucid.value_ "true"] <> [Lucid.checked_ | isChecked])
    Lucid.toHtml text

-- | A date field.
date ::
  -- | Name of the query parameter
  Text ->
  -- | Label for a screen reader
  Text ->
  -- | Current value, as @YYYY-MM-DD@
  Text ->
  Lucid.Html ()
date name ariaLabel value =
  Lucid.input_
    [ Lucid.type_ "date",
      Lucid.name_ name,
      Lucid.value_ value,
      LucidBase.makeAttributes "aria-label" ariaLabel,
      class_ $ base controlClasses
    ]

--------------------------------------------------------------------------------
-- Buttons

-- | A small button that opens a dashboard page, such as the previous day.
button ::
  -- | URL of the page
  Text ->
  Lucid.Html () ->
  Lucid.Html ()
button url = buttonWith (Button.dashboardLink url)

-- | A small button with more modifiers. Use it for a button that does not
-- open a dashboard page.
buttonWith :: (Button.Spec -> Button.Spec) -> Lucid.Html () -> Lucid.Html ()
buttonWith modifier = Button.render (Button.defaults & Button.small & modifier)

-- | The main action of a page: a small primary button that opens a dashboard
-- page.
action ::
  -- | URL of the page
  Text ->
  Lucid.Html () ->
  Lucid.Html ()
action url = actionWith (Button.dashboardLink url)

-- | The main action of a page, with more modifiers. Use it for an action
-- that does not open a dashboard page.
actionWith :: (Button.Spec -> Button.Spec) -> Lucid.Html () -> Lucid.Html ()
actionWith modifier = Button.render (Button.defaults & Button.small & Button.primary & modifier)

--------------------------------------------------------------------------------
-- Tailwind

-- | Every class that this module renders itself. The buttons take their
-- classes from "Component.Button". "Component.Tailwind" puts these classes in
-- the safelist, because the top bar comes in an HTMX swap.
safelist :: [Text]
safelist =
  nub $
    controlClasses
      <> summaryClasses
      <> bulletClasses
      <> labelClasses
      <> formClasses
      <> searchClasses
      <> checkboxClasses
