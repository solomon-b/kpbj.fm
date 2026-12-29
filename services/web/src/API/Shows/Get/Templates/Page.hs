{-# LANGUAGE OverloadedRecordDot #-}

module API.Shows.Get.Templates.Page
  ( template,
    itemsFragment,
  )
where

--------------------------------------------------------------------------------

import API.Links (showsLinks)
import API.Types
import App.Pagination (pager)
import Component.Card.Show (renderShowCard)
import Component.InfiniteScroll qualified as InfiniteScroll
import Component.PageHeader (pageHeader)
import Component.Pager (Pager)
import Control.Monad (forM_, unless)
import Data.Foldable (traverse_)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_, desktop)
import Design.Tokens qualified as Tokens
import Domain.Types.Filter (Filter (..))
import Domain.Types.Page (Page (..))
import Domain.Types.ShowFilters (ShowFilters (..))
import Domain.Types.ShowSortBy (ShowSortBy (..))
import Domain.Types.StorageBackend (StorageBackend)
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Lucid.Alpine

--------------------------------------------------------------------------------

-- | Main shows list template.
template ::
  StorageBackend ->
  [ShowTags.ShowTagWithCount] ->
  Page Shows.Model ->
  ShowFilters ->
  Lucid.Html ()
template backend allTags page filters = do
  -- Page container with Alpine state for filter panel
  Lucid.div_ [xData_ "{ filterOpen: false }", class_ $ base [Tokens.fullWidth]] $ do
    -- Header row with filter button on mobile
    Lucid.div_ [class_ $ base ["relative", "flex", "justify-between", "items-start"]] $ do
      pageHeader "SHOWS"
      -- Mobile-only filter toggle button
      Lucid.button_
        [ xOnClick_ "filterOpen = !filterOpen",
          class_ $ do base ["flex", "items-center", Tokens.gap2, Tokens.px3, Tokens.py2]; desktop ["hidden"]
        ]
        $ do
          Lucid.span_ [class_ $ base [Tokens.textSm]] "≡"
          "Filter"

      -- Mobile: Collapsible Filter Panel - overlays content below
      Lucid.div_
        [ xShow_ "filterOpen",
          xTransitionEnter_ "transition ease-out duration-200 origin-top",
          xTransitionEnterStart_ "opacity-0 scale-y-0",
          xTransitionEnterEnd_ "opacity-100 scale-y-100",
          xTransitionLeave_ "transition ease-in duration-150 origin-top",
          xTransitionLeaveStart_ "opacity-100 scale-y-100",
          xTransitionLeaveEnd_ "opacity-0 scale-y-0",
          class_ $ do base ["absolute", "left-1/2", "-translate-x-1/2", "w-screen", "top-full", "z-20", Tokens.bgMain, "shadow-lg"]; desktop ["hidden"]
        ]
        $ do
          renderFilters allTags filters

    -- Desktop: Always-visible filters (hidden on mobile)
    Lucid.div_ [class_ $ do { base ["hidden", Tokens.mb6]; desktop ["block"] }] $ do
      renderFilters allTags filters

    -- Shows Grid
    if null (pageItems page)
      then InfiniteScroll.emptyFeed "No Shows Found" "Check back soon for new shows!"
      else InfiniteScroll.feed (showsPager filters page) [Lucid.id_ "shows-list", InfiniteScroll.cardGrid] (showCards backend page)

-- | The response to a scroll request: the show cards of one page, then the
-- sentinel or the end marker.
itemsFragment ::
  StorageBackend ->
  Page Shows.Model ->
  ShowFilters ->
  Lucid.Html ()
itemsFragment backend page filters = InfiniteScroll.feedItems (showsPager filters page) (showCards backend page)

-- | The cards of the shows on the page.
showCards :: StorageBackend -> Page Shows.Model -> Lucid.Html ()
showCards backend = traverse_ (renderShowCard backend)

-- | The pager of the shows list. Each page link keeps the filters.
showsPager :: ShowFilters -> Page a -> Pager
showsPager filters = pager link
  where
    link number =
      showsLinks.list
        (Just number)
        (fmap (Filter . Just) filters.sfTag)
        (fmap (Filter . Just) filters.sfStatus)
        (fmap (Filter . Just) filters.sfSearch)
        (fmap (Filter . Just) filters.sfSortBy)

-- | Render show filters (displayed in collapsible panel)
renderFilters :: [ShowTags.ShowTagWithCount] -> ShowFilters -> Lucid.Html ()
renderFilters allTags ShowFilters {sfTag = maybeTagId, sfStatus = maybeStatus, sfSearch = maybeSearch, sfSortBy = maybeSortBy} = do
  Lucid.div_ [class_ $ base [Tokens.p4]] $ do
    -- Stacked on mobile, horizontal row on desktop
    Lucid.form_ [Lucid.id_ "show-filters", class_ $ do { base ["space-y-4"]; desktop ["space-y-0", "flex", "items-end", Tokens.gap4, "flex-wrap"] }] $ do
      -- Search bar
      Lucid.div_ [class_ $ do { base []; desktop ["flex-1", "min-w-[200px]"] }] $ do
        Lucid.label_ [class_ $ base ["block", Tokens.textSm, Tokens.fontBold, Tokens.mb2], Lucid.for_ "search"] "Search"
        Lucid.input_
          [ Lucid.type_ "text",
            Lucid.id_ "search",
            Lucid.name_ "search",
            class_ $ base [Tokens.fullWidth, "border", Tokens.borderMuted, "px-3", Tokens.py2],
            Lucid.placeholder_ "Search shows...",
            Lucid.value_ (maybe "" display maybeSearch)
          ]

      -- Tag filter (dropdown from database)
      unless (null allTags) $ do
        Lucid.div_ [class_ $ do { base []; desktop ["flex-1", "min-w-[150px]"] }] $ do
          Lucid.label_ [class_ $ base ["block", Tokens.textSm, Tokens.fontBold, Tokens.mb2], Lucid.for_ "tag"] "Tag"
          Lucid.select_
            [ Lucid.id_ "tag",
              Lucid.name_ "tag",
              class_ $ base [Tokens.fullWidth, "border", Tokens.borderMuted, "px-3", Tokens.py2, Tokens.bgMain]
            ]
            $ do
              Lucid.option_ ([Lucid.value_ ""] <> [Lucid.selected_ "selected" | isNothing maybeTagId]) "All Tags"
              forM_ allTags $ \tag -> do
                let isSelected = Just (ShowTags.stwcId tag) == maybeTagId
                    tagIdText = display (ShowTags.stwcId tag)
                    tagLabel :: Text
                    tagLabel = ShowTags.stwcName tag <> " (" <> display (ShowTags.stwcCount tag) <> ")"
                Lucid.option_
                  ([Lucid.value_ tagIdText] <> [Lucid.selected_ "selected" | isSelected])
                  $ Lucid.toHtml tagLabel

      -- Status filter
      Lucid.div_ [class_ $ do { base []; desktop ["flex-1", "min-w-[120px]"] }] $ do
        Lucid.label_ [class_ $ base ["block", Tokens.textSm, Tokens.fontBold, Tokens.mb2], Lucid.for_ "status"] "Status"
        Lucid.select_
          [ Lucid.id_ "status",
            Lucid.name_ "status",
            class_ $ base [Tokens.fullWidth, "border", Tokens.borderMuted, "px-3", Tokens.py2, Tokens.bgMain]
          ]
          $ do
            Lucid.option_ ([Lucid.value_ ""] <> [Lucid.selected_ "selected" | isNothing maybeStatus]) "All Shows"
            Lucid.option_ ([Lucid.value_ "active"] <> [Lucid.selected_ "selected" | maybeStatus == Just Shows.Active]) "Active"
            Lucid.option_ ([Lucid.value_ "inactive"] <> [Lucid.selected_ "selected" | maybeStatus == Just Shows.Inactive]) "Inactive"

      -- Sort By filter
      Lucid.div_ [class_ $ do { base []; desktop ["flex-1", "min-w-[160px]"] }] $ do
        Lucid.label_ [class_ $ base ["block", Tokens.textSm, Tokens.fontBold, Tokens.mb2], Lucid.for_ "sortBy"] "Sort By"
        Lucid.select_
          [ Lucid.id_ "sortBy",
            Lucid.name_ "sortBy",
            class_ $ base [Tokens.fullWidth, "border", Tokens.borderMuted, "px-3", Tokens.py2, Tokens.bgMain]
          ]
          $ do
            Lucid.option_ ([Lucid.value_ "name_az"] <> [Lucid.selected_ "selected" | maybeSortBy == Just NameAZ || isNothing maybeSortBy]) "Name (A-Z)"
            Lucid.option_ ([Lucid.value_ "name_za"] <> [Lucid.selected_ "selected" | maybeSortBy == Just NameZA]) "Name (Z-A)"
            Lucid.option_ ([Lucid.value_ "created_newest"] <> [Lucid.selected_ "selected" | maybeSortBy == Just CreatedNewest]) "Newest First"
            Lucid.option_ ([Lucid.value_ "created_oldest"] <> [Lucid.selected_ "selected" | maybeSortBy == Just CreatedOldest]) "Oldest First"

      -- Action buttons
      Lucid.div_ [class_ $ base ["flex", Tokens.gap2]] $ do
        Lucid.button_
          [ Lucid.type_ "submit",
            class_ $ do base ["flex-1", Tokens.bgInverse, Tokens.fgInverse, Tokens.py2, Tokens.fontBold]; desktop ["flex-none", Tokens.px4]
          ]
          "Apply"
        Lucid.button_
          [ Lucid.type_ "button",
            Lucid.onclick_ "clearFilters()",
            class_ $ do base ["flex-1", "border", Tokens.borderMuted, Tokens.py2]; desktop ["flex-none", Tokens.px4]
          ]
          "Clear"

    -- JavaScript for form submission with HTMX.
    -- This script is rendered once per renderFilters call (mobile + desktop),
    -- so it uses querySelectorAll + a guard flag to ensure each form gets
    -- exactly one submit listener regardless of how many times the script runs.
    Lucid.script_ $
      "document.querySelectorAll('#show-filters').forEach(function(form) {\n"
        <> "  if (form._filterListenerAttached) return;\n"
        <> "  form._filterListenerAttached = true;\n"
        <> "  form.addEventListener('submit', function(e) {\n"
        <> "    e.preventDefault();\n"
        <> "    const formData = new FormData(this);\n"
        <> "    const params = new URLSearchParams();\n"
        <> "    for (const [key, value] of formData.entries()) {\n"
        <> "      if (value) params.append(key, value);\n"
        <> "    }\n"
        <> "    const url = '/shows' + (params.toString() ? '?' + params.toString() : '');\n"
        <> "    history.pushState({}, '', url);\n"
        <> "    htmx.ajax('GET', url, {target: '#main-content', swap: 'innerHTML'});\n"
        <> "  });\n"
        <> "});\n"
        <> "function clearFilters() {\n"
        <> "  document.querySelectorAll('#show-filters').forEach(function(form) { form.reset(); });\n"
        <> "  history.pushState({}, '', '/shows');\n"
        <> "  htmx.ajax('GET', '/shows', {target: '#main-content', swap: 'innerHTML'});\n"
        <> "}\n"
