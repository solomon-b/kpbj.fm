-- | Infinite scroll component using HTMX.
--
-- Provides sentinel-based infinite scroll that triggers loading when
-- the user scrolls near the bottom of the list. Falls back to traditional
-- pagination for browsers without JavaScript.
--
-- A public list page uses 'feed' for the full page and 'feedItems' for the
-- response to each scroll request. The sentinel functions are the parts that
-- "Component.Table" builds its own rows from.
module Component.InfiniteScroll
  ( -- * Feed
    feed,
    feedItems,
    emptyFeed,
    cardGrid,

    -- * Sentinel Element
    renderSentinel,

    -- * Loading Indicator
    renderLoadingIndicator,

    -- * End of Content
    renderEndOfContent,
  )
where

--------------------------------------------------------------------------------

import Component.Pager (Pager (..))
import Component.Pager qualified as Pager
import Data.Text (Text)
import Design (base, class_, desktop, tablet)
import Design.Tokens qualified as Tokens
import Lucid qualified
import Lucid.HTMX

--------------------------------------------------------------------------------

-- | A list with infinite scroll: the container with the first items, the
-- loading indicator, and the page links for a browser without JavaScript.
--
-- The container holds exactly the output of 'feedItems', so the first page
-- and each later page have the same markup.
--
-- Handle an empty list at the call site, with 'emptyFeed'.
feed ::
  Pager ->
  -- | Attributes of the container, such as its id and 'cardGrid'
  [Lucid.Attributes] ->
  -- | The items of the first page
  Lucid.Html () ->
  Lucid.Html ()
feed pager attributes items = do
  Lucid.div_ attributes (feedItems pager items)
  renderLoadingIndicator
  Lucid.noscript_ (Pager.publicLinks pager)

-- | The items of one page, then the sentinel for the next page, or the end
-- marker on the last page. This is the response to a scroll request.
--
-- The response replaces the sentinel that made the request, so the container
-- holds only items and one sentinel or end marker.
feedItems ::
  Pager ->
  -- | The items of the page
  Lucid.Html () ->
  Lucid.Html ()
feedItems pager items = do
  items
  maybe renderEndOfContent feedSentinel (pagerNext pager)

-- | The sentinel of a 'feed'. The next page replaces it.
feedSentinel :: Text -> Lucid.Html ()
feedSentinel nextPageUrl =
  Lucid.div_
    [ Lucid.id_ "load-more-sentinel",
      hxGet_ nextPageUrl,
      hxTrigger_ "revealed",
      hxSwap_ "outerHTML",
      hxIndicator_ "#loading-indicator",
      class_ $ base ["h-1", "col-span-full"] -- Span all grid columns to avoid blank spots
    ]
    mempty

-- | The message of a public list that has no items.
emptyFeed ::
  -- | Title
  Text ->
  -- | Message
  Text ->
  Lucid.Html ()
emptyFeed title message =
  Lucid.div_ [class_ $ base [Tokens.p8, "text-center"]] $ do
    Lucid.h2_ [class_ $ base [Tokens.textXl, Tokens.fontBold, Tokens.mb4]] (Lucid.toHtml title)
    Lucid.p_ [class_ $ base [Tokens.fgMuted]] (Lucid.toHtml message)

-- | The container classes of a feed of cards: one column on mobile, two on
-- tablet, and three on desktop.
cardGrid :: Lucid.Attributes
cardGrid = class_ $ do
  base ["grid", "grid-cols-1", Tokens.gap6]
  tablet ["grid-cols-2"]
  desktop ["grid-cols-3"]

--------------------------------------------------------------------------------

-- | Render the sentinel element that triggers infinite scroll.
--
-- The sentinel uses HTMX's 'revealed' trigger which fires when the element
-- enters the viewport. Each response should include a new sentinel with the
-- updated next page URL to create a chain of automatic loading.
--
-- Example:
--
-- > renderSentinel "/blog?page=2" "#blog-posts-list"
renderSentinel ::
  -- | URL for the next page of items
  Text ->
  -- | CSS selector for the container to append items to
  Text ->
  Lucid.Html ()
renderSentinel nextPageUrl targetSelector =
  Lucid.div_
    [ Lucid.id_ "load-more-sentinel",
      hxGet_ nextPageUrl,
      hxTrigger_ "revealed",
      hxTarget_ targetSelector,
      hxSwap_ "beforeend",
      hxIndicator_ "#loading-indicator",
      class_ $ base ["h-1", "col-span-full"] -- Span all grid columns to avoid blank spots
    ]
    mempty

-- | Render the loading indicator shown during HTMX requests.
--
-- Uses HTMX's built-in indicator system - the element is hidden by default
-- and shown automatically when a request using this indicator is in flight.
-- Requires CSS: @.htmx-indicator { display: none; } .htmx-request .htmx-indicator { display: flex; }@
renderLoadingIndicator :: Lucid.Html ()
renderLoadingIndicator =
  Lucid.div_
    [ Lucid.id_ "loading-indicator",
      class_ $ base ["htmx-indicator", "flex", "justify-center", "py-8"]
    ]
    $ Lucid.div_ [class_ $ base ["flex", "items-center", "gap-2"]]
    $ do
      -- Simple spinner using CSS animation
      Lucid.div_
        [ class_ $
            base
              [ "w-5",
                "h-5",
                "border-2",
                Tokens.borderMuted,
                "border-t-[var(--theme-fg)]",
                "rounded-full",
                "animate-spin"
              ]
        ]
        mempty
      Lucid.span_ "Loading more..."

-- | Render the end-of-content indicator when there are no more items to load.
--
-- This replaces the sentinel when hasMore = False, signaling to users
-- that they've reached the end of the list.
renderEndOfContent :: Lucid.Html ()
renderEndOfContent =
  Lucid.div_
    [ Lucid.id_ "end-of-content",
      class_ $ base ["text-center", "py-8", Tokens.fgMuted, "col-span-full"]
    ]
    mempty
