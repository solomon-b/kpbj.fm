{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Events.Get.Templates.Page
  ( template,
    renderEventRow,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEventsLinks, eventsLinks, rootLink)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    PaginationConfig (..),
    clickableCellAttrs,
    renderIndexTable,
    rowAttrs,
  )
import Component.TopBar qualified as TopBar
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.Events qualified as Events
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

-- | The button that opens the new event form.
newEventButton :: Lucid.Html ()
newEventButton =
  TopBar.action (rootLink dashboardEventsLinks.newGet) "New Event"

-- | Events list template
template ::
  [Events.Model] ->
  Int64 ->
  Bool ->
  Dashboard.Page
template events currentPage hasMore = Dashboard.page (Dashboard.TopBar mempty newEventButton) $ do
  -- Events table or empty state
  Card.section Card.TablePanel [Tokens.mb8] $
    if null events
      then renderEmptyState
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "events-table-body",
              itcHeaders =
                [ ColumnHeader "Title" AlignLeft,
                  ColumnHeader "Status" AlignLeft,
                  ColumnHeader "Start Date" AlignLeft,
                  ColumnHeader "Location" AlignLeft,
                  ColumnHeader "" AlignCenter
                ],
              itcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl}|] else Nothing,
              itcPaginationConfig =
                Just
                  PaginationConfig
                    { pcPrevPageUrl = if currentPage > 1 then Just [i|/#{prevPageUrl}|] else Nothing,
                      pcNextPageUrl = if hasMore then Just [i|/#{nextPageUrl}|] else Nothing,
                      pcCurrentPage = currentPage
                    }
            }
          (mapM_ renderEventRow events)
  where
    nextPageUrl :: Links.URI
    nextPageUrl = Links.linkURI $ dashboardEventsLinks.list (Just (currentPage + 1))
    prevPageUrl :: Links.URI
    prevPageUrl = Links.linkURI $ dashboardEventsLinks.list (Just (currentPage - 1))

renderEventRow :: Events.Model -> Lucid.Html ()
renderEventRow event =
  let eventId = event.emId
      eventSlug = event.emSlug
      title = event.emTitle
      status = event.emStatus
      startsAt = event.emStartsAt
      locationName = event.emLocationName
      detailUri = Links.linkURI $ dashboardEventsLinks.detail eventId eventSlug
      detailUrl = [i|/#{detailUri}|]
      editUrl = Links.linkURI $ dashboardEventsLinks.editGet eventId eventSlug
      viewUrl = Links.linkURI $ eventsLinks.detailWithSlug eventId eventSlug
      deleteUrl = Links.linkURI $ dashboardEventsLinks.delete eventId eventSlug
      featureUrl = Links.linkURI $ dashboardEventsLinks.feature eventId eventSlug
      eventIdText = display eventId
      rowId = [i|event-row-#{eventIdText}|] :: Text
      isFeatured = event.emFeaturedOnHomepage
      featureLabel = if isFeatured then "Demote" :: Text else "Promote"
      rowSelector = "#" <> rowId :: Text
      deleteConfirmMessage =
        "Are you sure you want to delete the event \""
          <> display title
          <> "\"? This action cannot be undone."
   in do
        Lucid.tr_ (rowAttrs rowId) $ do
          Lucid.td_ (clickableCellAttrs detailUrl) $
            Lucid.span_ [Lucid.class_ Tokens.fontBold] $
              Lucid.toHtml title

          Lucid.td_ (clickableCellAttrs detailUrl) $
            renderStatusBadge status

          Lucid.td_ (clickableCellAttrs detailUrl) $ do
            Lucid.div_ [Lucid.class_ Tokens.textSm] $ Lucid.toHtml (formatDateTime startsAt)

          Lucid.td_ (clickableCellAttrs detailUrl) $ do
            Lucid.div_ [Lucid.class_ Tokens.textSm] $ Lucid.toHtml locationName

          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
            Button.group $ do
              Button.render (Button.defaults & Button.dashboardLink [i|/#{editUrl}|]) "Edit"
              Button.render (Button.defaults & Button.pageLink [i|/#{viewUrl}|]) "View"
              Button.render
                ( Button.defaults
                    & Button.with
                      [ hxPost_ [i|/#{featureUrl}|],
                        hxTarget_ rowSelector,
                        hxSwap_ "outerHTML"
                      ]
                )
                (Lucid.toHtml featureLabel)
              Button.render
                ( Button.defaults
                    & Button.danger
                    & Button.with
                      [ hxDelete_ [i|/#{deleteUrl}|],
                        hxTarget_ "#main-content",
                        hxSwap_ "innerHTML",
                        hxConfirm_ deleteConfirmMessage
                      ]
                )
                "Delete"

renderStatusBadge :: Events.Status -> Lucid.Html ()
renderStatusBadge = \case
  Events.Published -> Badge.badge Badge.Regular Badge.Success "Published"
  Events.Draft -> Badge.badge Badge.Regular Badge.Warning "Draft"

renderEmptyState :: Lucid.Html ()
renderEmptyState = do
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] "No events found."
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] "Create a new event to get started."

formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y" . utcToPacific
