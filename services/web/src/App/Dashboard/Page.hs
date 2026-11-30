-- | A dashboard page: the content of its top bar, and its body.
--
-- A page template builds a 'Page'. The dashboard frame draws the top bar on
-- every page. It puts the show selector before the content of the page, and
-- the "Back to Site" link after it.
--
-- > import App.Dashboard.Page qualified as Dashboard
-- >
-- > template users filters =
-- >   Dashboard.page (Dashboard.TopBar (filtersUI filters) newUserButton) $ do
-- >     usersTable users
--
-- A page with nothing for the top bar gives 'mempty'.
--
-- The body of a page has the full width. A form or a detail page puts its
-- body in a narrow column with 'narrow':
--
-- > template form = Dashboard.narrow $ Dashboard.page mempty form
module App.Dashboard.Page
  ( -- * Top Bar
    TopBar (..),

    -- * Page
    Page (..),
    page,
    narrow,

    -- * Width
    Width (..),
  )
where

--------------------------------------------------------------------------------

import Component.Column (Width (..))
import Lucid qualified

--------------------------------------------------------------------------------

-- | The content of the top bar that a page supplies.
data TopBar = TopBar
  { -- | The left part: summary text, filters, or date navigation
    tbLeading :: Lucid.Html (),
    -- | The right part: the action button
    tbTrailing :: Lucid.Html ()
  }

instance Semigroup TopBar where
  (<>) :: TopBar -> TopBar -> TopBar
  TopBar leadingA trailingA <> TopBar leadingB trailingB =
    TopBar (leadingA <> leadingB) (trailingA <> trailingB)

instance Monoid TopBar where
  mempty :: TopBar
  mempty = TopBar mempty mempty

-- | A dashboard page.
data Page = Page
  { pageTopBar :: TopBar,
    -- | How much of the width the body uses. The top bar always has the
    -- full width.
    pageWidth :: Width,
    pageBody :: Lucid.Html ()
  }

-- | A page from the content of its top bar and its body. The body has the
-- full width, which suits a list, a table, or a report.
page :: TopBar -> Lucid.Html () -> Page
page topBar = Page topBar Wide

-- | The same page with its body in a narrow column in the center. Use it
-- for a form or a detail page.
narrow :: Page -> Page
narrow p = p {pageWidth = Narrow}
