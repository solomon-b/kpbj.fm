-- | The content column of a page: how much of the available width the
-- content uses.
--
-- A page for a scan, such as a list or a report, uses the full width. A page
-- for text entry or for a read, such as a form or a detail page, uses a
-- narrow column in the center, so its lines and its fields stay short.
--
-- > import Component.Column qualified as Column
-- >
-- > Column.column Column.Narrow formHtml
module Component.Column
  ( -- * Width
    Width (..),

    -- * Rendering
    column,
    classes,

    -- * Tailwind
    safelist,
  )
where

--------------------------------------------------------------------------------

import Data.Text (Text)
import Design (base, class_)
import Lucid qualified

--------------------------------------------------------------------------------

-- | The width of the content of a page.
data Width
  = -- | The full width that the frame gives.
    Wide
  | -- | A column in the center, 72rem at most. The maximum is in rem, so it
    -- follows the text size. In a space narrower than the maximum, the
    -- column fills the space.
    Narrow
  deriving stock (Eq, Show, Enum, Bounded)

-- | The classes of a column with this width.
classes :: Width -> [Text]
classes = \case
  Wide -> []
  Narrow -> ["w-full", "max-w-6xl", "mx-auto"]

-- | Content in a column of this width. Wide content gets no element.
column :: Width -> Lucid.Html () -> Lucid.Html ()
column = \case
  Wide -> id
  width -> Lucid.div_ [class_ $ base (classes width)]

-- | Every class that this module can render. "Component.Tailwind" puts them in
-- the safelist, because a narrow page can first appear in an HTMX swap.
safelist :: [Text]
safelist = foldMap classes [minBound .. maxBound]
