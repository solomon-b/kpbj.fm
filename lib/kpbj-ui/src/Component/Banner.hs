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
module Component.Banner
  ( -- * Types
    BannerType (..),
    bannerTypeName,
    bannerTypeFromName,

    -- * Banners
    bannerItem,
    renderBanner,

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
-- Tailwind

-- | Every class of a banner, for every banner type. "Component.Tailwind" puts
-- them in the safelist, because a banner can first appear in an HTMX swap.
safelist :: [Text]
safelist = nub (iconClasses <> foldMap typeClasses [minBound .. maxBound])
  where
    typeClasses bannerType =
      boxClasses bannerType
        <> tintClasses bannerType
        <> titleClasses bannerType
        <> messageClasses bannerType
