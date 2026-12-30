{-# LANGUAGE QuasiQuotes #-}

-- | Notification banners.
--
-- Every banner comes from 'bannerItem'. A banner gets to the screen in one
-- of three ways:
--
-- * In an HTMX response. 'renderBanner' wraps the banner in an out of band
--   swap that appends it to the container.
-- * In a full page. The frame renders the flash message of the request into
--   'bannerContainer'.
-- * From the browser. @window.showBanner@ copies one of the
--   'bannerTemplates' and appends it to the container.
--
-- Banners float over the page and stack. The user removes one with a click
-- at any place on it, and a page change removes all of them.
--
-- A float is a fourth way to the screen. 'floatItem' shows a notification
-- that waits for the user. A frame that has floats renders them into
-- 'floatSlot'. A float stays until the user opens it with its link or closes
-- it with its button. A page change does not remove it.
module Component.Banner
  ( -- * Types
    BannerType (..),
    bannerTypeName,
    bannerTypeFromName,

    -- * Banners
    bannerItem,
    renderBanner,

    -- * Floats
    floatItem,
    floatMoreLine,
    floatSlot,
    floatSlotId,

    -- * Frame parts
    bannerContainer,
    bannerContainerId,
    bannerTemplates,
    bannerTemplateId,

    -- * Tailwind
    safelist,
  )
where

--------------------------------------------------------------------------------

import Data.Foldable (find, traverse_)
import Data.List (nub)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Lucid qualified
import Lucid.Base qualified as LucidBase
import Lucid.HTMX (hxPost_, hxSwap_, hxTarget_)

--------------------------------------------------------------------------------

-- | The type of notification banner to display.
data BannerType
  = Success
  | Error
  | Warning
  | Info
  deriving stock (Show, Eq, Enum, Bounded)

-- | The name of a banner type in the flash cookie and in @window.showBanner@.
bannerTypeName :: BannerType -> Text
bannerTypeName = \case
  Success -> "success"
  Error -> "error"
  Warning -> "warning"
  Info -> "info"

-- | The banner type with a name. The inverse of 'bannerTypeName'.
bannerTypeFromName :: Text -> Maybe BannerType
bannerTypeFromName name = find ((== name) . bannerTypeName) [minBound .. maxBound]

--------------------------------------------------------------------------------

-- | One banner. A click at any place on it closes it.
--
-- The title and the message have data attributes, so the browser can fill
-- them in a copy of a template.
bannerItem ::
  -- | The type of banner (determines styling)
  BannerType ->
  -- | Title
  Text ->
  -- | Message
  Text ->
  Lucid.Html ()
bannerItem bannerType title message =
  -- The whole banner closes on a click. It has the role of a button, so the
  -- Enter key and the Space key close it too.
  Lucid.div_
    [ LucidBase.makeAttributes "data-banner" (bannerTypeName bannerType),
      class_ $ base (boxClasses bannerType),
      LucidBase.makeAttributes "role" "button",
      Lucid.tabindex_ "0",
      Lucid.title_ "Click to dismiss",
      Lucid.onclick_ "this.remove()",
      Lucid.onkeydown_ "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.remove(); }"
    ]
    $ Lucid.div_ [class_ $ base (tintClasses bannerType)]
    $ do
      Lucid.span_ [class_ $ base iconClasses] $ Lucid.toHtml icon
      Lucid.div_ $ do
        Lucid.h3_ [LucidBase.makeAttributes "data-banner-title" "", class_ $ base (titleClasses bannerType)] $ Lucid.toHtml title
        Lucid.p_ [LucidBase.makeAttributes "data-banner-message" "", class_ $ base (messageClasses bannerType)] $ Lucid.toHtml message
  where
    icon = case bannerType of
      Success -> "✓" :: Text
      Error -> "✕"
      Warning -> "⚠"
      Info -> "ℹ"

-- | The box of a banner. The banner floats over the page, so the box has the
-- page background below the tint, and the page does not show through. The
-- container lets clicks through, so the box takes them back.
boxClasses :: BannerType -> [Text]
boxClasses bannerType = [Tokens.bgMain, Tokens.border2, borderColor, Tokens.fullWidth, "pointer-events-auto", "cursor-pointer", "rounded", "overflow-hidden"]
  where
    (_, borderColor, _) = colorClasses bannerType

-- | The tinted area inside the box, with the content of the banner.
tintClasses :: BannerType -> [Text]
tintClasses bannerType = [bgColor, Tokens.p4, "flex", "items-center", Tokens.gap4]
  where
    (bgColor, _, _) = colorClasses bannerType

iconClasses :: [Text]
iconClasses = [Tokens.text2xl]

titleClasses :: BannerType -> [Text]
titleClasses bannerType = [Tokens.fontBold, textColor]
  where
    (_, _, textColor) = colorClasses bannerType

messageClasses :: BannerType -> [Text]
messageClasses bannerType = [Tokens.textSm, textColor]
  where
    (_, _, textColor) = colorClasses bannerType

-- | The tint, the border color, and the text color of a banner type.
colorClasses :: BannerType -> (Text, Text, Text)
colorClasses = \case
  Success -> (Tokens.successBg, Tokens.successBorder, Tokens.successText)
  Error -> (Tokens.errorBg, Tokens.errorBorder, Tokens.errorText)
  Warning -> (Tokens.warningBg, Tokens.warningBorder, Tokens.warningText)
  Info -> (Tokens.infoBg, Tokens.infoBorder, Tokens.infoText)

-- | A banner for an HTMX response.
--
-- The out of band swap appends the banner to @#banner-container@. HTMX
-- inserts the children of the wrapper, not the wrapper itself.
renderBanner ::
  -- | The type of banner (determines styling)
  BannerType ->
  -- | Title
  Text ->
  -- | Message
  Text ->
  Lucid.Html ()
renderBanner bannerType title message =
  Lucid.div_ [LucidBase.makeAttributes "hx-swap-oob" ("beforeend:#" <> bannerContainerId)] $
    bannerItem bannerType title message

--------------------------------------------------------------------------------

-- | The ID of the banner container element in the frame.
bannerContainerId :: Text
bannerContainerId = "banner-container"

-- | The banner container of a frame, with the banners of a full page.
--
-- The container floats over the page, in the top right corner of the window
-- and below the top bar of the dashboard. A banner does not move the content
-- of the page. The container is above a modal, so a banner from a dialog
-- shows. Its empty space lets a click through to the page below.
--
-- An out of band swap appends to the container and does not replace it, so
-- it keeps these classes. Put it at any place in the body of a frame.
bannerContainer :: Lucid.Html () -> Lucid.Html ()
bannerContainer =
  Lucid.div_
    [ Lucid.id_ bannerContainerId,
      class_ $ base ["fixed", "top-20", "right-4", "z-[60]", "flex", "flex-col", Tokens.gap2, "w-96", "max-w-[calc(100vw-2rem)]", "pointer-events-none"]
    ]

-- | The ID of the template for a banner type.
bannerTemplateId :: BannerType -> Text
bannerTemplateId bannerType = [i|banner-template-#{bannerTypeName bannerType}|]

-- | One hidden template for each banner type. @window.showBanner@ copies
-- them, so the browser holds no banner markup of its own.
--
-- Put them outside 'bannerContainer', or the container is never empty.
bannerTemplates :: Lucid.Html ()
bannerTemplates = traverse_ template [minBound .. maxBound]
  where
    template bannerType =
      Lucid.template_ [Lucid.id_ (bannerTemplateId bannerType)] $
        bannerItem bannerType "" ""

--------------------------------------------------------------------------------
-- Floats

-- | The ID of the element that holds the floats.
floatSlotId :: Text
floatSlotId = "notification-floats"

-- | The empty floats element. Put it inside 'bannerContainer' in a frame that
-- has floats.
--
-- The banners that arrive later come after it in the container. The class
-- @order-last@ keeps the floats below the banners. The slot has no gap and no
-- height while it is empty.
floatSlot :: Lucid.Html ()
floatSlot = Lucid.div_ [Lucid.id_ floatSlotId, class_ $ base floatSlotClasses] mempty

-- | One float. It stays until the user opens it or closes it.
--
-- The title and the body are one plain link to the notification. The button
-- sends a POST to the close URL, and HTMX removes the float from the page.
floatItem ::
  -- | Title
  Text ->
  -- | Body. The float shows 2 lines of it.
  Text ->
  -- | URL that opens the notification (a plain link)
  Text ->
  -- | URL that closes the float (an HTMX POST)
  Text ->
  Lucid.Html ()
floatItem title body openUrl closeUrl =
  Lucid.div_ [LucidBase.makeAttributes "data-float" "", class_ $ base floatBoxClasses] $
    Lucid.div_ [class_ $ base (tintClasses Info)] $ do
      Lucid.a_ [Lucid.href_ openUrl, class_ $ base floatLinkClasses] $ do
        Lucid.h3_ [class_ $ base floatTitleClasses] $ Lucid.toHtml title
        Lucid.p_ [class_ $ base floatBodyClasses] $ Lucid.toHtml body
      Lucid.button_
        [ Lucid.type_ "button",
          hxPost_ closeUrl,
          hxTarget_ "closest [data-float]",
          hxSwap_ "delete",
          LucidBase.makeAttributes "aria-label" "Close",
          class_ $ base floatCloseClasses
        ]
        "✕"

-- | The line below the floats, such as "2 more notifications". It links to
-- the inbox.
floatMoreLine ::
  -- | The number of notifications that have no float
  Int ->
  -- | URL of the inbox
  Text ->
  Lucid.Html ()
floatMoreLine count inboxUrl =
  Lucid.a_ [Lucid.href_ inboxUrl, class_ $ base floatMoreClasses] $
    Lucid.toHtml label
  where
    label :: Text
    label
      | count == 1 = "1 more notification"
      | otherwise = [i|#{count} more notifications|]

-- | The box of a float. It is the box of an Info banner. A click on it does
-- nothing, so it has no pointer cursor.
floatBoxClasses :: [Text]
floatBoxClasses = filter (/= "cursor-pointer") (boxClasses Info)

-- | The slot is a flex column with the gap of the container. It is last in the
-- container, and it has no gap when it is empty.
floatSlotClasses :: [Text]
floatSlotClasses = ["flex", "flex-col", Tokens.gap2, "order-last", "empty:hidden"]

-- | The link area. @min-w-0@ lets a long word shrink inside the flex row.
floatLinkClasses :: [Text]
floatLinkClasses = ["block", "flex-1", "min-w-0"]

floatTitleClasses :: [Text]
floatTitleClasses = [Tokens.fontBold, Tokens.infoText, "break-words"]

floatBodyClasses :: [Text]
floatBodyClasses = [Tokens.textSm, Tokens.infoText, "break-words", "line-clamp-2"]

-- | The close button. It has the padding and the hover background of a bare
-- Info button, so the click area is larger than the glyph.
floatCloseClasses :: [Text]
floatCloseClasses = [Tokens.infoText, Tokens.p2, "rounded", Tokens.hoverBg, "cursor-pointer", "shrink-0"]

floatMoreClasses :: [Text]
floatMoreClasses = [Tokens.textSm, Tokens.infoText, "pointer-events-auto", "underline", "text-right"]

--------------------------------------------------------------------------------
-- Tailwind

-- | Every class of a banner, for every banner type, and of the floats.
-- "Component.Tailwind" puts them in the safelist, because a banner can first
-- appear in an HTMX swap.
safelist :: [Text]
safelist = nub (iconClasses <> foldMap typeClasses [minBound .. maxBound] <> floatClasses)
  where
    floatClasses =
      floatBoxClasses
        <> tintClasses Info
        <> floatSlotClasses
        <> floatLinkClasses
        <> floatTitleClasses
        <> floatBodyClasses
        <> floatCloseClasses
        <> floatMoreClasses
    typeClasses bannerType =
      boxClasses bannerType
        <> tintClasses bannerType
        <> titleClasses bannerType
        <> messageClasses bannerType
