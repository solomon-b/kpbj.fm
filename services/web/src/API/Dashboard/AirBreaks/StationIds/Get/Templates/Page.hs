{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.AirBreaks.StationIds.Get.Templates.Page
  ( template,
    itemsFragment,
    renderStationIdRow,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardStationIdsLinks, rootLink)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import App.Pagination (pager)
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.InlineAudioPlayer (renderInlineAudioPlayer)
import Component.Pager (Pager)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    renderIndexTable,
    renderTableFragment,
    rowAttrs,
  )
import Component.TopBar qualified as TopBar
import Data.String.Interpolate (i)
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Effects.Database.Tables.StationIds qualified as StationIds
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Station IDs list template
-- | The button that opens the upload form.
uploadButton :: Lucid.Html ()
uploadButton =
  TopBar.action (rootLink dashboardStationIdsLinks.newGet) "Upload Station ID"

template ::
  StorageBackend ->
  Page StationIds.StationIdWithCreator ->
  UserMetadata.Model ->
  Dashboard.Page
template backend page _userMeta = Dashboard.page (Dashboard.TopBar mempty uploadButton) $ do
  -- Station IDs table or empty state
  Card.section Card.TablePanel [Tokens.mb8] $
    if null (pageItems page)
      then renderEmptyState
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "station-ids-table-body",
              itcHeaders = stationIdsHeaders,
              itcPager = Just (stationIdsPager page)
            }
          (stationIdRows backend page)

-- | The response to a scroll request: the station ID rows of one page, then
-- the sentinel row or the end row.
itemsFragment :: StorageBackend -> Page StationIds.StationIdWithCreator -> Lucid.Html ()
itemsFragment backend page =
  renderTableFragment
    (length stationIdsHeaders)
    (stationIdsPager page)
    (stationIdRows backend page)

-- | The column headers of the station IDs table.
stationIdsHeaders :: [ColumnHeader]
stationIdsHeaders =
  [ ColumnHeader "Title" AlignLeft,
    ColumnHeader "Creator" AlignLeft,
    ColumnHeader "Created" AlignLeft,
    ColumnHeader "Play" AlignCenter,
    ColumnHeader "" AlignCenter
  ]

-- | The rows of the station IDs on the page.
stationIdRows :: StorageBackend -> Page StationIds.StationIdWithCreator -> Lucid.Html ()
stationIdRows backend = mapM_ (renderStationIdRow backend)

-- | The pager of the station IDs list. The route has no other parameters.
stationIdsPager :: Page a -> Pager
stationIdsPager =
  pager $ \number ->
    dashboardStationIdsLinks.list (Just number)

-- | Render a single station ID row with audio player
renderStationIdRow :: StorageBackend -> StationIds.StationIdWithCreator -> Lucid.Html ()
renderStationIdRow backend stationId =
  let stationIdId = stationId.siwcId
      title = stationId.siwcTitle
      creatorName = stationId.siwcCreatorDisplayName
      createdAt = stationId.siwcCreatedAt
      audioPath = stationId.siwcAudioFilePath
      stationIdIdText = display stationIdId
      rowId = [i|station-id-row-#{stationIdIdText}|]
      deleteUrl = Links.linkURI $ dashboardStationIdsLinks.delete stationIdId
      deleteConfirmMessage =
        "Are you sure you want to delete the station ID \""
          <> display title
          <> "\"? This action cannot be undone."
      audioUrl = buildMediaUrl backend audioPath
   in do
        Lucid.tr_ (rowAttrs rowId) $ do
          -- Title cell
          Lucid.td_ [class_ $ base [Tokens.p4]] $
            Lucid.span_ [Lucid.class_ Tokens.fontBold] $
              Lucid.toHtml title

          -- Creator cell
          Lucid.td_ [class_ $ base [Tokens.p4]] $
            Lucid.span_ [Lucid.class_ Tokens.textSm] $
              Lucid.toHtml creatorName

          -- Created date cell
          Lucid.td_ [class_ $ base [Tokens.p4]] $
            Lucid.div_ [Lucid.class_ Tokens.textSm] $
              Lucid.toHtml (formatDateTime createdAt)

          -- Audio player cell
          Lucid.td_ [class_ $ base [Tokens.p4, "text-center"]] $
            renderInlineAudioPlayer audioUrl

          -- Actions cell
          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
            Button.group $ do
              Button.downloadLink audioUrl
              Button.render
                ( Button.defaults
                    & Button.danger
                    & Button.with
                      [ hxDelete_ [i|/#{deleteUrl}|],
                        hxTarget_ ("#" <> rowId),
                        hxSwap_ "outerHTML",
                        hxConfirm_ deleteConfirmMessage
                      ]
                )
                "Delete"

-- | Render empty state when no station IDs exist
renderEmptyState :: Lucid.Html ()
renderEmptyState = do
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] "No station IDs uploaded yet."
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] "Upload a new station ID to get started."

-- | Format a datetime for display
formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y"
