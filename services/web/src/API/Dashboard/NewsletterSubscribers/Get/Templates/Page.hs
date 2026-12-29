{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.NewsletterSubscribers.Get.Templates.Page
  ( template,
    itemsFragment,
    renderSubscriberRow,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardNewsletterSubscribersLinks)
import API.Types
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
    renderIndexTable,
    renderTableFragment,
    rowAttrs,
  )
import Component.TopBar qualified as TopBar
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Page (Page (..))
import Effects.Database.Tables.NewsletterSubscribers qualified as NewsletterSubscribers
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Subscriber count and search form for the top bar.
filtersUI ::
  -- | Current search term, if any
  Maybe Text ->
  -- | Total subscriber count for the current search
  Int64 ->
  Lucid.Html ()
filtersUI mSearch total = do
  TopBar.summary [Lucid.toHtml $ (show total :: String) <> " subscriber" <> (if total == 1 then "" else "s")]
  TopBar.filters [i|/#{listUri}|] $
    TopBar.search "search" "Search by email..." mSearch
  where
    listUri :: Links.URI
    listUri = Links.linkURI $ dashboardNewsletterSubscribersLinks.list Nothing Nothing

-- | "Bulk Add" action button of the top bar.
actionButton :: Lucid.Html ()
actionButton =
  let bulkUri = Links.linkURI dashboardNewsletterSubscribersLinks.bulkGet
   in TopBar.action [i|/#{bulkUri}|] "Bulk Add"

-- | Newsletter subscribers list template.
template ::
  -- | Subscribers on the current page.
  Page NewsletterSubscribers.Model ->
  -- | Total subscriber count for the current search filter.
  Int64 ->
  -- | Current search term, if any.
  Maybe Text ->
  Dashboard.Page
template page total mSearch = Dashboard.page (Dashboard.TopBar (filtersUI mSearch total) actionButton) $ do
  Card.section Card.TablePanel [Tokens.mb8] $
    if total == 0
      then renderEmptyState mSearch
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "subscribers-table-body",
              itcHeaders = subscribersHeaders,
              itcPager = Just (subscribersPager mSearch page)
            }
          (subscriberRows page)

-- | The response to a scroll request: the subscriber rows of one page, then
-- the sentinel row or the end row.
itemsFragment ::
  -- | Subscribers on the current page.
  Page NewsletterSubscribers.Model ->
  -- | Current search term, if any.
  Maybe Text ->
  Lucid.Html ()
itemsFragment page mSearch =
  renderTableFragment
    (length subscribersHeaders)
    (subscribersPager mSearch page)
    (subscriberRows page)

-- | The column headers of the subscribers table.
subscribersHeaders :: [ColumnHeader]
subscribersHeaders =
  [ ColumnHeader "Email" AlignLeft,
    ColumnHeader "Subscribed On" AlignLeft,
    ColumnHeader "Mailchimp" AlignLeft,
    ColumnHeader "" AlignCenter
  ]

-- | The rows of the subscribers on the page.
subscriberRows :: Page NewsletterSubscribers.Model -> Lucid.Html ()
subscriberRows = mapM_ renderSubscriberRow

-- | The pager of the subscribers list. Each page link keeps the search.
subscribersPager :: Maybe Text -> Page a -> Pager
subscribersPager mSearch =
  pager $ \number ->
    dashboardNewsletterSubscribersLinks.list mSearch (Just number)

-- | Render a single subscriber row, with a per-row delete button.
renderSubscriberRow :: NewsletterSubscribers.Model -> Lucid.Html ()
renderSubscriberRow subscriber =
  let subId = NewsletterSubscribers.mId subscriber
      subIdText = display subId
      rowId :: Text
      rowId = [i|subscriber-row-#{subIdText}|]
      rowSelector :: Text
      rowSelector = "#" <> rowId
      deleteUri = Links.linkURI $ dashboardNewsletterSubscribersLinks.delete subId
      deleteUrl :: Text
      deleteUrl = [i|/#{deleteUri}|]
      confirmMessage :: Text
      confirmMessage =
        "Delete subscriber \"" <> display (NewsletterSubscribers.mEmail subscriber) <> "\"? This cannot be undone."
   in Lucid.tr_ (rowAttrs rowId) $ do
        Lucid.td_ [class_ $ base [Tokens.p4]] $
          Lucid.span_ [Lucid.class_ Tokens.textSm] $
            Lucid.toHtml (display (NewsletterSubscribers.mEmail subscriber))

        Lucid.td_ [class_ $ base [Tokens.p4]] $
          Lucid.span_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] $
            Lucid.toHtml (formatDateTime (NewsletterSubscribers.mCreatedAt subscriber))

        Lucid.td_ [class_ $ base [Tokens.p4]] $
          renderMailchimpBadge (NewsletterSubscribers.mMailchimpStatus subscriber)

        Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
          Button.group $
            Button.render
              ( Button.defaults
                  & Button.danger
                  & Button.with
                    [ hxDelete_ deleteUrl,
                      hxTarget_ rowSelector,
                      hxSwap_ "outerHTML",
                      hxConfirm_ confirmMessage
                    ]
              )
              "Delete"

-- | Render a colored pill for the Mailchimp sync status.
--
--  * @\"subscribed\"@ → green Success
--  * @\"pending\"@    → yellow Warning
--  * @\"error\"@      → red Error
--  * @\"unsubscribed\"@ / @\"cleaned\"@ → muted Info (only briefly visible
--    before the reconcile job removes the row)
--  * @Nothing@        → muted em-dash (never synced; pre-bootstrap rows)
renderMailchimpBadge :: Maybe Text -> Lucid.Html ()
renderMailchimpBadge = \case
  Nothing ->
    Lucid.span_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] $
      Lucid.toHtml @Text "—"
  Just status ->
    let (tone, label) = badgeStyle status
     in Badge.badge Badge.Regular tone $ Lucid.toHtml label
  where
    badgeStyle :: Text -> (Badge.Tone, Text)
    badgeStyle = \case
      "subscribed" -> (Badge.Success, "Subscribed")
      "pending" -> (Badge.Warning, "Pending")
      "error" -> (Badge.Error, "Error")
      "unsubscribed" -> (Badge.Neutral, "Unsubscribed")
      "cleaned" -> (Badge.Neutral, "Cleaned")
      other -> (Badge.Neutral, other)

renderEmptyState :: Maybe Text -> Lucid.Html ()
renderEmptyState mSearch =
  Card.card Card.EmptyState [] $ do
    case mSearch of
      Just search ->
        Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] $
          Lucid.toHtml $
            "No subscribers match \"" <> search <> "\"."
      Nothing -> do
        Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] "No newsletter subscribers yet."
        Lucid.p_ [class_ $ base [Tokens.fgMuted, "mt-2"]] "Bulk add subscribers to get started."

-- | Format a UTC timestamp as a human-readable date string.
formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y"
