{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Shows.Get.Templates.Page
  ( template,
    itemsFragment,
    renderShowRow,

    -- * Types
    IsAdmin,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardShowsLinks, rootLink)
import API.Types (DashboardShowsRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import App.Pagination (pager)
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.Pager (Pager)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    clickableCellAttrs,
    renderIndexTable,
    renderTableFragment,
  )
import Component.TopBar (Option (..))
import Component.TopBar qualified as TopBar
import Control.Monad (when)
import Data.Maybe (isNothing)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Filter (Filter (..))
import Domain.Types.Page (Page (..))
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Type alias for readability.
type IsAdmin = Bool

-- | The button that opens the new show form.
newShowButton :: Lucid.Html ()
newShowButton = TopBar.action (rootLink dashboardShowsLinks.newGet) "New Show"

-- | The filter form of the top bar.
filtersUI :: Maybe Text -> Maybe Shows.Status -> Bool -> Lucid.Html ()
filtersUI queryFilter statusFilter deletedView =
  TopBar.filters (rootLink $ dashboardShowsLinks.list Nothing Nothing Nothing False) $ do
    TopBar.search "q" "Search..." queryFilter
    TopBar.select
      "status"
      [ Option "" "All Statuses" (isNothing statusFilter),
        Option "active" "Active" (statusFilter == Just Shows.Active),
        Option "inactive" "Inactive" (statusFilter == Just Shows.Inactive)
      ]
    TopBar.checkbox "deleted" "Deleted only" deletedView

-- | Shows list template: the filters and the new show button for the top
-- bar, and the table.
template ::
  IsAdmin ->
  Bool ->
  Page Shows.ShowWithHostInfo ->
  Maybe Text ->
  Maybe Shows.Status ->
  Dashboard.Page
template isAdmin deletedView page maybeQuery maybeStatusFilter = Dashboard.page (Dashboard.TopBar (filtersUI maybeQuery maybeStatusFilter deletedView) newShowButton) $ do
  -- Shows table or empty state
  Card.section Card.TablePanel [Tokens.mb8] $
    if null (pageItems page)
      then renderEmptyState deletedView maybeQuery
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "shows-table-body",
              itcHeaders = showsHeaders,
              itcPager = Just (showsPager deletedView maybeQuery maybeStatusFilter page)
            }
          (showRows isAdmin deletedView page)

-- | The response to a scroll request: the show rows of one page, then the
-- sentinel row or the end row.
itemsFragment ::
  IsAdmin ->
  Bool ->
  Page Shows.ShowWithHostInfo ->
  Maybe Text ->
  Maybe Shows.Status ->
  Lucid.Html ()
itemsFragment isAdmin deletedView page maybeQuery maybeStatusFilter =
  renderTableFragment
    (length showsHeaders)
    (showsPager deletedView maybeQuery maybeStatusFilter page)
    (showRows isAdmin deletedView page)

-- | The column headers of the shows table.
showsHeaders :: [ColumnHeader]
showsHeaders =
  [ ColumnHeader "Title" AlignLeft,
    ColumnHeader "Status" AlignLeft,
    ColumnHeader "Hosts" AlignLeft,
    ColumnHeader "" AlignCenter
  ]

-- | The rows of the shows on the page.
showRows :: IsAdmin -> Bool -> Page Shows.ShowWithHostInfo -> Lucid.Html ()
showRows isAdmin deletedView = mapM_ (renderShowRow isAdmin deletedView)

-- | The pager of the shows list. Each page link keeps the filters.
showsPager :: Bool -> Maybe Text -> Maybe Shows.Status -> Page a -> Pager
showsPager deletedView maybeQuery maybeStatusFilter =
  pager $ \number ->
    dashboardShowsLinks.list
      (Just number)
      (Just (Filter maybeQuery))
      (Just (Filter maybeStatusFilter))
      deletedView

renderShowRow :: IsAdmin -> Bool -> Shows.ShowWithHostInfo -> Lucid.Html ()
renderShowRow isAdmin deletedView showInfo =
  let showSlug = showInfo.swhiSlug
      showTitle = showInfo.swhiTitle
      showDetailUri = Links.linkURI $ dashboardShowsLinks.detail showSlug Nothing
      showDetailUrl = [i|/#{showDetailUri}|]
      showEditUrl = Links.linkURI $ dashboardShowsLinks.editGet showSlug
      showDeleteUri = Links.linkURI $ dashboardShowsLinks.delete showSlug
      showDeleteUrl = [i|/#{showDeleteUri}|]
      showRestoreUri = Links.linkURI $ dashboardShowsLinks.restorePost showSlug
      showRestoreUrl = [i|/#{showRestoreUri}|] :: Text
   in do
        Lucid.tr_
          [class_ $ base ["border-b-2", Tokens.borderMuted, Tokens.hoverBg]]
          $ do
            Lucid.td_ (clickableCellAttrs showDetailUrl) $
              Lucid.span_ [Lucid.class_ Tokens.fontBold] $
                Lucid.toHtml showInfo.swhiTitle

            Lucid.td_ (clickableCellAttrs showDetailUrl) $
              if deletedView
                then renderDeletedBadge
                else renderStatusBadge showInfo.swhiStatus

            Lucid.td_ (clickableCellAttrs showDetailUrl) $ do
              case showInfo.swhiHostNames of
                Nothing -> Lucid.span_ [class_ $ base [Tokens.fgMuted, "italic"]] "No hosts"
                Just names -> do
                  Lucid.span_ [] $ Lucid.toHtml names
                  Lucid.span_ [class_ $ base [Tokens.fgMuted, "ml-2"]] $
                    Lucid.toHtml $
                      "(" <> show showInfo.swhiHostCount <> ")"

            Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
              Button.group $
                if deletedView
                  then
                    -- Restore action (admin only)
                    when isAdmin $
                      Button.render
                        ( Button.defaults
                            & Button.with
                              [ hxPost_ showRestoreUrl,
                                hxTarget_ "closest tr",
                                hxSwap_ "outerHTML swap:1s"
                              ]
                        )
                        "Restore"
                  else do
                    Button.render (Button.defaults & Button.dashboardLink [i|/#{showEditUrl}|]) "Edit"
                    -- Delete (admin only)
                    when isAdmin $
                      Button.render
                        ( Button.defaults
                            & Button.danger
                            & Button.with
                              [ hxDelete_ showDeleteUrl,
                                hxTarget_ "closest tr",
                                hxSwap_ "outerHTML swap:1s",
                                hxConfirm_ [i|Are you sure you want to delete "#{showTitle}"? You can restore it later from the Deleted view.|]
                              ]
                        )
                        "Delete"

renderStatusBadge :: Shows.Status -> Lucid.Html ()
renderStatusBadge = \case
  Shows.Active -> Badge.badge Badge.Regular Badge.Success "Active"
  Shows.Inactive -> Badge.badge Badge.Regular Badge.Plain "Inactive"

renderDeletedBadge :: Lucid.Html ()
renderDeletedBadge = Badge.badge Badge.Regular Badge.Error "Deleted"

renderEmptyState :: Bool -> Maybe Text -> Lucid.Html ()
renderEmptyState deletedView maybeQuery = do
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] $
      if deletedView
        then "No deleted shows."
        else case maybeQuery of
          Nothing -> "No shows found. Create your first show!"
          Just query -> Lucid.toHtml $ "No shows found matching \"" <> query <> "\"."
