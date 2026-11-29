{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.EmailSends.Get.Templates.Page
  ( Filters (..),
    template,
    filterForm,
    renderRow,
    statusBadge,
    pageUrl,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardEmailSendsLink)
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Component.Input qualified as Input
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    PaginationConfig (..),
    TableConfig (..),
    renderIndexTable,
    renderTableWithBodyId,
    rowAttrs,
  )
import Data.Int (Int64)
import Data.List (find, nub)
import Data.Maybe (fromMaybe)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.EmailSends qualified as EmailSends
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | The filters of the list. 'Nothing' skips a filter.
data Filters = Filters
  { fLabel :: Maybe Text,
    fStatus :: Maybe EmailSends.Status,
    -- | Text to find in the recipient or the subject
    fSearch :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The URL of a page of the list with the given filters.
pageUrl :: Filters -> Int64 -> Text
pageUrl filters page = [i|/#{uri}|]
  where
    uri :: Links.URI
    uri =
      Links.linkURI $
        dashboardEmailSendsLink filters.fLabel (EmailSends.statusText <$> filters.fStatus) filters.fSearch (Just page)

-- | Email sends page template.
template ::
  -- | Counts for each label and status
  [EmailSends.CountRow] ->
  -- | Current filters
  Filters ->
  -- | Sends on the current page
  [EmailSends.Model] ->
  -- | Current page number (1-indexed)
  Int64 ->
  -- | Whether another page exists
  Bool ->
  Lucid.Html ()
template counts filters rows currentPage hasMore = do
  renderCounts counts
  Card.section Card.TablePanel [Tokens.mb8] $
    if null rows
      then renderEmptyState filters
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "email-sends-table-body",
              itcHeaders =
                [ ColumnHeader "TIME" AlignLeft,
                  ColumnHeader "LABEL" AlignLeft,
                  ColumnHeader "RECIPIENT" AlignLeft,
                  ColumnHeader "SUBJECT" AlignLeft,
                  ColumnHeader "STATUS" AlignLeft
                ],
              itcNextPageUrl = nextUrl,
              itcPaginationConfig =
                Just
                  PaginationConfig
                    { pcPrevPageUrl = if currentPage > 1 then Just (pageUrl filters (currentPage - 1)) else Nothing,
                      pcNextPageUrl = nextUrl,
                      pcCurrentPage = currentPage
                    }
            }
          (mapM_ renderRow rows)
  where
    nextUrl :: Maybe Text
    nextUrl = if hasMore then Just (pageUrl filters (currentPage + 1)) else Nothing

-- | The filter form for the top bar. It submits on a change of a control and
-- on the Enter key in the search field.
filterForm ::
  -- | Labels to offer
  [Text] ->
  -- | Current filters
  Filters ->
  Lucid.Html ()
filterForm labels filters =
  Lucid.form_
    [ hxGet_ [i|/#{listUri}|],
      hxTarget_ "#main-content",
      hxPushUrl_ "true",
      hxTrigger_ "change, submit",
      class_ $ base ["flex", "items-center", Tokens.gap3]
    ]
    $ do
      Input.input
        [ Lucid.type_ "search",
          Lucid.name_ "search",
          Lucid.value_ (fromMaybe "" filters.fSearch),
          Lucid.placeholder_ "Search recipient or subject..."
        ]
      Input.select [Lucid.name_ "label"] $ do
        Lucid.option_ [Lucid.value_ ""] "All labels"
        mapM_ (\label -> option (filters.fLabel == Just label) label label) labels
      Input.select [Lucid.name_ "status"] $ do
        Lucid.option_ [Lucid.value_ ""] "All statuses"
        mapM_
          (\status -> option (filters.fStatus == Just status) (EmailSends.statusText status) (statusLabel status))
          [minBound .. maxBound]
  where
    listUri :: Links.URI
    listUri = Links.linkURI $ dashboardEmailSendsLink Nothing Nothing Nothing Nothing

    option :: Bool -> Text -> Text -> Lucid.Html ()
    option isSelected value text =
      Lucid.option_ ([Lucid.value_ value] <> [Lucid.selected_ "selected" | isSelected]) (Lucid.toHtml text)

-- | The counts block. It has one row for each label.
renderCounts :: [EmailSends.CountRow] -> Lucid.Html ()
renderCounts = \case
  [] -> mempty
  counts ->
    Card.section Card.TablePanel [Tokens.mb8] $
      renderTableWithBodyId
        "email-counts-body"
        TableConfig
          { headers =
              ColumnHeader "LABEL" AlignLeft
                : [ColumnHeader (Text.toUpper (EmailSends.statusText status)) AlignLeft | status <- statuses],
            wrapperClass = "overflow-x-auto",
            tableClass = "w-full"
          }
        (mapM_ (renderCountRow counts) (nub (EmailSends.crLabel <$> counts)))
  where
    statuses :: [EmailSends.Status]
    statuses = [minBound .. maxBound]

renderCountRow :: [EmailSends.CountRow] -> Text -> Lucid.Html ()
renderCountRow counts label =
  Lucid.tr_ (rowAttrs [i|email-counts-#{label}|]) $ do
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, Tokens.fontBold]] $ Lucid.toHtml label
    mapM_ renderCell [minBound .. maxBound]
  where
    renderCell :: EmailSends.Status -> Lucid.Html ()
    renderCell status =
      Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]] $
        Lucid.toHtml $
          case find (\row -> EmailSends.crLabel row == label && EmailSends.crStatus row == status) counts of
            Nothing -> cellText 0 0
            Just row -> cellText (EmailSends.crLast24h row) (EmailSends.crLast7d row)

    -- A cell names both periods, so each number explains itself.
    cellText :: Int64 -> Int64 -> Text
    cellText last24h last7d = [i|24h: #{last24h} · 7d: #{last7d}|]

-- | Render one send. A send with an error has a second line for the error.
renderRow :: EmailSends.Model -> Lucid.Html ()
renderRow send = do
  Lucid.tr_ mainRowAttrs $ do
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, Tokens.fgMuted]] $
      Lucid.toHtml (formatDateTime (EmailSends.mFinishedAt send))
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm]] $ Lucid.toHtml (EmailSends.mLabel send)
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "break-words"]] $ Lucid.toHtml (EmailSends.mRecipient send)
    Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "break-words"]] $ Lucid.toHtml (EmailSends.mSubject send)
    Lucid.td_ [class_ $ base [Tokens.p4]] $ statusBadge (EmailSends.mStatus send)
  mapM_ renderErrorRow (EmailSends.mError send)
  where
    rowId :: Text
    rowId = [i|email-send-row-#{EmailSends.unId (EmailSends.mId send)}|]

    -- The border goes under the error line when the send has one.
    mainRowAttrs :: [Lucid.Attributes]
    mainRowAttrs = case EmailSends.mError send of
      Nothing -> rowAttrs rowId
      Just _ -> [Lucid.id_ rowId, class_ $ base [Tokens.hoverBg]]

    renderErrorRow :: Text -> Lucid.Html ()
    renderErrorRow err =
      Lucid.tr_ [class_ $ base ["border-b", Tokens.borderMuted]] $
        Lucid.td_ [Lucid.colspan_ "5", class_ $ base [Tokens.px4, "pb-4", Tokens.textSm, Tokens.fgMuted, "break-words", "whitespace-pre-wrap"]] $
          Lucid.toHtml err

-- | The badge of a status. The text is the status in upper case.
statusBadge :: EmailSends.Status -> Lucid.Html ()
statusBadge status = Badge.badge Badge.Regular tone $ Lucid.toHtml (statusLabel status)
  where
    tone :: Badge.Tone
    tone = case status of
      EmailSends.Sent -> Badge.Success
      EmailSends.Failed -> Badge.Error
      EmailSends.Timeout -> Badge.Warning
      EmailSends.Skipped -> Badge.Info

statusLabel :: EmailSends.Status -> Text
statusLabel = Text.toUpper . EmailSends.statusText

renderEmptyState :: Filters -> Lucid.Html ()
renderEmptyState filters =
  Card.card Card.EmptyState [] $
    Lucid.p_ [class_ $ base [Tokens.textXl, Tokens.fgMuted]] $
      if filters == Filters Nothing Nothing Nothing
        then "No email sends yet."
        else "No email sends match the filters."

-- | Format a UTC timestamp as the Pacific date and time.
formatDateTime :: UTCTime -> String
formatDateTime = formatTime defaultTimeLocale "%b %d, %Y %H:%M" . utcToPacific
