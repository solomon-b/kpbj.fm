-- | The position of one page in a paginated list, and the plain links that
-- step through the pages.
--
-- An infinite scroll list reads the next page from a 'Pager'. The links here
-- are the fallback for a browser without JavaScript.
module Component.Pager
  ( Pager (..),
    publicLinks,
  )
where

--------------------------------------------------------------------------------

import Data.Int (Int64)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Lucid qualified

--------------------------------------------------------------------------------

-- | The number of the current page, and the URLs of the pages next to it.
-- A URL is 'Nothing' when that page does not exist.
data Pager = Pager
  { pagerNumber :: Int64,
    pagerPrev :: Maybe Text,
    pagerNext :: Maybe Text
  }
  deriving stock (Show, Eq)

-- | The previous link, the page number, and the next link, in the public
-- look. A link with no page is muted text.
--
-- The links are plain @href@ links, because this block is for a browser
-- without JavaScript.
publicLinks :: Pager -> Lucid.Html ()
publicLinks pager =
  Lucid.div_ [Lucid.id_ "pagination-controls", class_ $ base ["flex", "justify-center", Tokens.mt8]] $
    Lucid.div_ [class_ $ base ["flex", "items-center", "space-x-2"]] $ do
      step "‹ Previous" (pagerPrev pager)
      Lucid.span_ [class_ $ base [Tokens.px3, "py-1", Tokens.bgInverse, Tokens.fgInverse, Tokens.fontBold]] $
        Lucid.toHtml (show (pagerNumber pager))
      step "Next ›" (pagerNext pager)
  where
    step :: Text -> Maybe Text -> Lucid.Html ()
    step label = \case
      Just url ->
        Lucid.a_ [Lucid.href_ url, class_ $ base [Tokens.px3, "py-1", Tokens.fgPrimary, Tokens.hoverBg]] (Lucid.toHtml label)
      Nothing ->
        Lucid.span_ [class_ $ base [Tokens.px3, "py-1", Tokens.fgMuted]] (Lucid.toHtml label)
