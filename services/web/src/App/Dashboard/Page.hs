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
module App.Dashboard.Page
  ( -- * Top Bar
    TopBar (..),

    -- * Page
    Page (..),
    page,
  )
where

--------------------------------------------------------------------------------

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
    pageBody :: Lucid.Html ()
  }

-- | A page from the content of its top bar and its body.
page :: TopBar -> Lucid.Html () -> Page
page = Page
