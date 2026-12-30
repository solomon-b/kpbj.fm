{-# LANGUAGE QuasiQuotes #-}

-- | The inbox page: the notifications of the user, newest first.
module API.Dashboard.Notifications.Get.Templates.Page
  ( template,
    pageRows,
    renderRow,
    summary,
    summaryOob,
    pageUrl,
    formatTimestamp,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import App.Notifications (Rendered (..), render)
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.InfiniteScroll (renderEndOfContent, renderLoadingIndicator, sentinelAttributes)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    TableConfig (..),
    renderTableWithBodyId,
    rowAttrs,
  )
import Component.TopBar qualified as TopBar
import Control.Monad (when)
import Data.Maybe (isNothing)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Effects.Notifications (Item (..))
import Lucid qualified
import Lucid.Base qualified as LucidBase
import Lucid.HTMX

--------------------------------------------------------------------------------
-- URLs

-- | The URL of the page of the inbox after a cursor.
pageUrl ::
  -- | Unread only
  Bool ->
  -- | The id of the last row of the page before
  Notifications.Id ->
  Text
pageUrl unreadOnly before = rootLink (dashboardNotificationsLinks.list unreadOnly (Just before))

-- | The URL of the inbox, with no filter and no cursor.
inboxUrl :: Text
inboxUrl = rootLink (dashboardNotificationsLinks.list False Nothing)

--------------------------------------------------------------------------------
-- Page

-- | The inbox page.
template ::
  -- | The effective role of the user
  UserRole ->
  Notifications.Counts ->
  -- | Unread only
  Bool ->
  -- | The notifications on the page
  [Item] ->
  -- | The cursor of the next page, if another page exists
  Maybe Notifications.Id ->
  Dashboard.Page
template role counts unreadOnly items next =
  Dashboard.page (Dashboard.TopBar leading trailing) $
    Card.section Card.TablePanel [Tokens.mb8] $
      if null items
        then renderEmptyState unreadOnly
        else do
          renderTableWithBodyId "notifications-table-body" tableConfig (pageRows unreadOnly items next)
          renderLoadingIndicator
  where
    tableConfig :: TableConfig
    tableConfig =
      TableConfig
        { headers = columnHeaders,
          wrapperClass = "overflow-x-auto",
          tableClass = "w-full"
        }

    leading :: Lucid.Html ()
    leading = summary counts <> filterForm unreadOnly

    -- Staff and Admin can write a message.
    trailing :: Lucid.Html ()
    trailing = do
      when (role >= Staff) newMessageButton
      markAllReadButton

columnHeaders :: [ColumnHeader]
columnHeaders =
  [ ColumnHeader "" AlignLeft,
    ColumnHeader "Notification" AlignLeft,
    ColumnHeader "Source" AlignLeft,
    ColumnHeader "Time" AlignLeft,
    ColumnHeader "" AlignRight
  ]

-- | The rows of one page, then the sentinel row, or the end row on the last
-- page. The table body of the page holds them, and they are the response to
-- a scroll request.
--
-- The inbox finds a page by a cursor, and 'Component.Table.renderIndexTable'
-- takes a pager with page numbers. So the inbox builds its table from the
-- parts of that function, and has no page links for a browser with no
-- JavaScript.
pageRows ::
  -- | Unread only
  Bool ->
  -- | The notifications on the page
  [Item] ->
  -- | The cursor of the next page, if another page exists
  Maybe Notifications.Id ->
  Lucid.Html ()
pageRows unreadOnly items next = do
  mapM_ renderRow items
  sentinelRow (pageUrl unreadOnly <$> next)

-- | The row that loads the next page when it comes into view, or the end row
-- when no other page exists. It is a copy of the sentinel row of
-- "Component.Table", which does not export it.
sentinelRow ::
  -- | The URL of the next page
  Maybe Text ->
  Lucid.Html ()
sentinelRow = \case
  Just nextUrl ->
    Lucid.tr_ (sentinelAttributes nextUrl) $
      Lucid.td_ [Lucid.colspan_ columnCount, class_ $ base ["h-1"]] mempty
  Nothing ->
    Lucid.tr_ [] $
      Lucid.td_ [Lucid.colspan_ columnCount] renderEndOfContent
  where
    columnCount :: Text
    columnCount = Text.pack (show (length columnHeaders))

-- | The filter form of the top bar.
filterForm ::
  -- | Unread only
  Bool ->
  Lucid.Html ()
filterForm unreadOnly =
  TopBar.filters inboxUrl $
    TopBar.checkbox "unread" "Unread only" unreadOnly

-- | The button that opens the message form. It is a small secondary button,
-- because "Mark All Read" is the main action of the page.
newMessageButton :: Lucid.Html ()
newMessageButton =
  TopBar.button (rootLink dashboardNotificationsLinks.newGet) "New Message"

-- | The "Mark All Read" action. The response is the inbox with no filter, so
-- the action also puts the URL of the inbox in the browser history.
markAllReadButton :: Lucid.Html ()
markAllReadButton =
  TopBar.actionWith
    (Button.with [hxPost_ readAllUrl, hxTarget_ "#main-content", hxPushUrl_ inboxUrl])
    "Mark All Read"
  where
    readAllUrl :: Text
    readAllUrl = rootLink dashboardNotificationsLinks.readAll

renderEmptyState ::
  -- | Unread only
  Bool ->
  Lucid.Html ()
renderEmptyState unreadOnly =
  Card.card Card.EmptyState [] $
    Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] $
      if unreadOnly then "No unread notifications." else "No notifications."

--------------------------------------------------------------------------------
-- Summary

-- | The id of the summary element. "Mark Read" replaces it out of band.
summaryId :: Text
summaryId = "notifications-summary"

-- | The summary of the top bar, such as "3 unread • 6 total".
summary :: Notifications.Counts -> Lucid.Html ()
summary = summaryWith []

-- | The summary as an out of band swap, for a response that changes a count.
summaryOob :: Notifications.Counts -> Lucid.Html ()
summaryOob = summaryWith [hxSwapOob_ "true"]

summaryWith :: [Lucid.Attributes] -> Notifications.Counts -> Lucid.Html ()
summaryWith attrs counts =
  Lucid.div_ (Lucid.id_ summaryId : attrs) $
    TopBar.summary
      [ Lucid.toHtml ([i|#{Notifications.cUnread counts} unread|] :: Text),
        Lucid.toHtml ([i|#{Notifications.cTotal counts} total|] :: Text)
      ]

--------------------------------------------------------------------------------
-- Row

-- | One notification. An unread row has the marker, a bold title, and the
-- "Mark Read" button. The title is a plain link to the open route, so the
-- browser loads the page that the open route sends it to.
renderRow :: Item -> Lucid.Html ()
renderRow item =
  Lucid.tr_ (rowAttrs rowId) $ do
    Lucid.td_ [class_ $ base [Tokens.p4, "w-4"]] $
      if isUnread then unreadMarker else mempty
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]] $ do
      Lucid.a_ [Lucid.href_ openUrl, class_ $ base [titleWeight, "break-words", "hover:underline"]] $
        Lucid.toHtml rendered.title
      Lucid.p_ [class_ $ base [Tokens.fgMuted, "break-words", "line-clamp-2"]] $
        Lucid.toHtml rendered.body
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, Tokens.fgMuted, "whitespace-nowrap"]] $
      Lucid.toHtml rendered.source
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, Tokens.fgMuted, "whitespace-nowrap"]] $
      Lucid.toHtml (formatTimestamp (itemCreatedAt item))
    Lucid.td_ [class_ $ base [Tokens.p4, "text-right"]] $
      if isUnread then markReadButton else mempty
  where
    rendered :: Rendered
    rendered = render (itemNotification item)

    isUnread :: Bool
    isUnread = isNothing (itemReadAt item)

    titleWeight :: Text
    titleWeight = if isUnread then Tokens.fontBold else Tokens.fontNormal

    rowId :: Text
    rowId = [i|notification-row-#{Notifications.unId (itemId item)}|]

    openUrl :: Text
    openUrl = rootLink (dashboardNotificationsLinks.open (itemId item))

    markReadButton :: Lucid.Html ()
    markReadButton =
      Button.render
        ( Button.defaults
            & Button.small
            & Button.with
              [ hxPost_ (rootLink (dashboardNotificationsLinks.markRead (itemId item))),
                hxTarget_ "closest tr",
                hxSwap_ "outerHTML"
              ]
        )
        "Mark Read"

-- | The square that marks an unread row.
unreadMarker :: Lucid.Html ()
unreadMarker =
  Lucid.span_
    [ class_ $ base ["inline-block", "w-2", "h-2", Tokens.bgInverse],
      Lucid.role_ "img",
      LucidBase.makeAttributes "aria-label" "Unread"
    ]
    mempty

-- | A time as the Pacific date and clock time, such as "Jun 30, 2026 8:30 PM".
formatTimestamp :: UTCTime -> Text
formatTimestamp = Text.pack . formatTime defaultTimeLocale "%b %-d, %Y %-I:%M %p" . utcToPacific
