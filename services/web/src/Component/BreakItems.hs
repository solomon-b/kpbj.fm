{-# LANGUAGE QuasiQuotes #-}

-- | Shared rendering for the staff break item dashboard sections.
--
-- PSAs, underwriting announcements, and station announcements are one table.
-- They are separate dashboard sections so each can carry its own permission
-- gate. Everything they draw is the same apart from the URLs they point at,
-- the noun they call a row, and the audio limit, so every section renders
-- through here.
--
-- A section supplies a 'SectionUrls' and gets the list page, the infinite
-- scroll fragment, the upload form, and the edit form.
module Component.BreakItems
  ( -- * Section Description
    SectionUrls (..),
    UnderwritingFields (..),

    -- * Rendering
    renderListPage,
    renderItemsFragment,
    renderUploadForm,
    renderEditForm,
    audioHint,
    reviewStatusBadge,

    -- * Formatting
    formatDuration,
    formatRange,
    formatDay,

    -- * Shared Constants
    audioMaxSizeMb,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardUnderwritersLinks, rootLink)
import API.Types (DashboardUnderwritersRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.InlineAudioPlayer (renderInlineAudioPlayer)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    PaginationConfig (..),
    renderIndexTable,
    renderTableFragment,
    rowAttrs,
  )
import Component.TopBar qualified as TopBar
import Control.Monad (forM_)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Time (Day, defaultTimeLocale, formatTime)
import Design (base, class_)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Domain.BreakPlanner (categoryMaxSeconds, underwritingDailyCap)
import Domain.Types.PageNumber (PageNumber (..))
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Domain.Types.Timezone (formatDate)
import Effects.Database.Tables.BreakItems qualified as BreakItems
import Effects.Database.Tables.Underwriters qualified as Underwriters
import Lucid qualified
import Lucid.Form.Builder
import Lucid.HTMX (hxConfirm_, hxDelete_, hxSwap_, hxTarget_)
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

-- | Everything one break item section needs in order to draw itself.
--
-- The sections differ only in these values.
data SectionUrls = SectionUrls
  { -- | Which rows this section owns. The upload form reads its length limit
    -- and its copy rules from this.
    suCategory :: BreakItems.Category,
    -- | What one row is called, singular. For example @\"PSA\"@.
    suNoun :: Text,
    -- | What many rows are called. For example @\"PSAs\"@.
    suNounPlural :: Text,
    -- | The list page for a given page number.
    suListUrl :: PageNumber -> Links.URI,
    -- | The upload form.
    suNewGetUrl :: Links.URI,
    -- | Where the upload form posts.
    suNewPostUrl :: Links.URI,
    -- | The edit form for one row.
    suEditGetUrl :: BreakItems.Id -> Links.URI,
    -- | Where the edit form posts.
    suEditPostUrl :: BreakItems.Id -> Links.URI,
    -- | Where a row delete goes.
    suDeleteUrl :: BreakItems.Id -> Links.URI,
    -- | DOM id for the table body, which the infinite scroll appends into.
    --
    -- Must be unique on the page and must match between 'renderListPage' and
    -- 'renderItemsFragment'.
    suTableBodyId :: Text,
    -- | The staged upload resource type this section claims against.
    suUploadType :: Text
  }

-- | What the underwriting form adds. The PSA form has none of it.
data UnderwritingFields = UnderwritingFields
  { ufUnderwriters :: [Underwriters.Model],
    ufSelected :: Maybe Underwriters.Id,
    -- | Underwriters with an announcement active today.
    ufActiveUnderwriters :: Int,
    -- | Show breaks today, which is how many underwriting slots the day has.
    ufShowBreaksToday :: Int
  }

-- | The largest audio file a break item may carry, in megabytes.
--
-- Break items run for seconds, not minutes, so this is the station ID limit
-- rather than the ephemeral upload limit.
audioMaxSizeMb :: Int
audioMaxSizeMb = 50

--------------------------------------------------------------------------------
-- List Page

-- | The list page for one section.
renderListPage ::
  -- | Builds the audio URL of each row
  StorageBackend ->
  SectionUrls ->
  -- | Underwriter names by id. Present for the underwriting section, which
  -- adds the underwriter column.
  Maybe (Map Underwriters.Id Text) ->
  [BreakItems.Model] ->
  PageNumber ->
  -- | Whether a further page exists
  Bool ->
  Dashboard.Page
renderListPage backend urls mNames items (PageNumber pageNum) hasMore = Dashboard.page (Dashboard.TopBar mempty (renderActionButton urls)) $ do
  Card.section Card.TablePanel [Tokens.mb8] $
    if null items
      then renderEmptyState urls
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = urls.suTableBodyId,
              itcHeaders = columnHeaders mNames,
              itcNextPageUrl = if hasMore then Just (nextPageUrl urls pageNum) else Nothing,
              itcPaginationConfig =
                Just
                  PaginationConfig
                    { pcPrevPageUrl =
                        if pageNum > 1 then Just (prevPageUrl urls pageNum) else Nothing,
                      pcNextPageUrl = if hasMore then Just (nextPageUrl urls pageNum) else Nothing,
                      pcCurrentPage = pageNum
                    }
            }
          (mapM_ (renderRow backend urls mNames) items)

-- | The new rows alone, for an infinite scroll append.
renderItemsFragment ::
  -- | Builds the audio URL of each row
  StorageBackend ->
  SectionUrls ->
  -- | Underwriter names by id, as for 'renderListPage'
  Maybe (Map Underwriters.Id Text) ->
  [BreakItems.Model] ->
  PageNumber ->
  -- | Whether a further page exists
  Bool ->
  Lucid.Html ()
renderItemsFragment backend urls mNames items (PageNumber pageNum) hasMore =
  renderTableFragment
    (length (columnHeaders mNames))
    ("#" <> urls.suTableBodyId)
    (if hasMore then Just (nextPageUrl urls pageNum) else Nothing)
    (mapM_ (renderRow backend urls mNames) items)

-- | The table columns. The underwriting section adds the underwriter.
columnHeaders :: Maybe (Map Underwriters.Id Text) -> [ColumnHeader]
columnHeaders mNames =
  [ColumnHeader "Title" AlignLeft]
    <> maybe [] (const [ColumnHeader "Underwriter" AlignLeft]) mNames
    <> [ ColumnHeader "Length" AlignLeft,
         ColumnHeader "On Air" AlignLeft,
         ColumnHeader "Play" AlignCenter,
         ColumnHeader "" AlignCenter
       ]

-- | The list page URL for one page number.
--
-- The URI is bound before the quasiquote because the interpolation splice reads
-- @urls.suListUrl@ as function composition rather than as a record field.
pageUrl :: SectionUrls -> Int64 -> Text
pageUrl urls pageNum =
  let uri = urls.suListUrl (PageNumber pageNum)
   in [i|/#{uri}|]

nextPageUrl :: SectionUrls -> Int64 -> Text
nextPageUrl urls pageNum = pageUrl urls (pageNum + 1)

prevPageUrl :: SectionUrls -> Int64 -> Text
prevPageUrl urls pageNum = pageUrl urls (pageNum - 1)

-- | One table row, with a play button and a download link.
renderRow :: StorageBackend -> SectionUrls -> Maybe (Map Underwriters.Id Text) -> BreakItems.Model -> Lucid.Html ()
renderRow backend urls mNames item =
  let itemId = item.bimId
      audioUrl = buildMediaUrl backend item.bimAudioFilePath
      itemIdText = display itemId
      rowId = [i|break-item-row-#{itemIdText}|]
      -- Built outside the quasiquote: the interpolation splice does not parse
      -- record dot syntax.
      editUri = urls.suEditGetUrl itemId
      deleteUri = urls.suDeleteUrl itemId
      editUrl = [i|/#{editUri}|] :: Text
      deleteUrl = [i|/#{deleteUri}|] :: Text
      deleteConfirmMessage =
        "Are you sure you want to delete the "
          <> Text.toLower urls.suNoun
          <> " \""
          <> display item.bimTitle
          <> "\"? It will stop airing immediately."
   in Lucid.tr_ (rowAttrs rowId) $ do
        Lucid.td_ [class_ $ base [Tokens.p4]] $
          Lucid.span_ [Lucid.class_ Tokens.fontBold] $
            Lucid.toHtml item.bimTitle

        forM_ mNames $ \names -> do
          Lucid.td_ [class_ $ base [Tokens.p4]] $
            Lucid.span_ [Lucid.class_ Tokens.textSm] $
              Lucid.toHtml (maybe "" (\uw -> Map.findWithDefault "" uw names) item.bimUnderwriterId)

        Lucid.td_ [class_ $ base [Tokens.p4]] $
          Lucid.span_ [Lucid.class_ Tokens.textSm] $
            Lucid.toHtml (formatDuration item.bimDurationSeconds)

        Lucid.td_ [class_ $ base [Tokens.p4]] $
          Lucid.span_ [Lucid.class_ Tokens.textSm] $
            Lucid.toHtml (formatRange item.bimStartsOn item.bimEndsOn)

        Lucid.td_ [class_ $ base [Tokens.p4, "text-center"]] $
          renderInlineAudioPlayer audioUrl

        Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
          Button.group $ do
            Button.downloadLink audioUrl
            Button.render (Button.defaults & Button.dashboardLink editUrl) "Edit"
            Button.render
              ( Button.defaults
                  & Button.danger
                  & Button.with
                    [ hxDelete_ deleteUrl,
                      hxTarget_ ("#" <> rowId),
                      hxSwap_ "outerHTML",
                      hxConfirm_ deleteConfirmMessage
                    ]
              )
              "Delete"

renderEmptyState :: SectionUrls -> Lucid.Html ()
renderEmptyState urls =
  Card.card Card.EmptyState [] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl, Theme.fgMuted]] $
      Lucid.toHtml ("No " <> Text.toLower urls.suNounPlural <> " uploaded yet.")
    Lucid.p_ [class_ $ base [Theme.fgMuted, "mt-2"]] $
      Lucid.toHtml ("Upload one to start filling break windows." :: Text)

-- | The upload button of the top bar.
renderActionButton :: SectionUrls -> Lucid.Html ()
renderActionButton urls =
  TopBar.action newUrl (Lucid.toHtml ("Upload " <> urls.suNoun))
  where
    newUri = urls.suNewGetUrl
    newUrl = [i|/#{newUri}|] :: Text

--------------------------------------------------------------------------------
-- Forms

-- | The upload form.
renderUploadForm ::
  SectionUrls ->
  -- | Staged upload endpoint, which bypasses Cloudflare in production
  Text ->
  -- | The default first air date
  Day ->
  -- | Present for the underwriting section
  Maybe UnderwritingFields ->
  Lucid.Html ()
renderUploadForm urls uploadUrl startsOn mUf =
  renderBreakItemForm
    urls
    [i|/#{newPostUri}|]
    "UPLOAD"
    (Just uploadUrl)
    (formatDay startsOn)
    ""
    ""
    mUf
  where
    -- Built outside the quasiquote: the interpolation splice does not parse
    -- record dot syntax.
    newPostUri = urls.suNewPostUrl

-- | The edit form, filled in from an existing row.
--
-- The audio field is absent. Replacing the audio of a spot that is already
-- airing would change what ran under a title the reports already name, so a new
-- recording is a new row.
renderEditForm ::
  SectionUrls ->
  BreakItems.Model ->
  -- | Present for the underwriting section
  Maybe UnderwritingFields ->
  Lucid.Html ()
renderEditForm urls item mUf =
  renderBreakItemForm
    urls
    [i|/#{editPostUri}|]
    "SAVE"
    Nothing
    (formatDay item.bimStartsOn)
    (maybe "" formatDay item.bimEndsOn)
    item.bimTitle
    mUf
  where
    -- Built outside the quasiquote: the interpolation splice does not parse
    -- record dot syntax.
    editPostUri = urls.suEditPostUrl item.bimId

-- | The body both forms share.
renderBreakItemForm ::
  SectionUrls ->
  -- | Where to post
  Text ->
  -- | Submit button text
  Text ->
  -- | Staged upload endpoint. Nothing omits the audio field entirely
  Maybe Text ->
  -- | Initial @starts_on@
  Text ->
  -- | Initial @ends_on@
  Text ->
  -- | Initial title
  Text ->
  -- | Present for the underwriting section
  Maybe UnderwritingFields ->
  Lucid.Html ()
renderBreakItemForm urls postUrl submitLabel mUploadUrl startsOn endsOn title mUf = do
  renderForm config form
  where
    cancelUrl = pageUrl urls 1
    nounLower = Text.toLower urls.suNoun
    underwritersUrl = rootLink dashboardUnderwritersLinks.list

    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = postUrl,
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcSectionLook = CardSections,
          fcHtmxSwap = Just "innerHTML"
        }

    form :: FormBuilder
    form = do
      section (Text.toUpper urls.suNoun <> " DETAILS") $ do
        textField "title" $ do
          label "Title"
          placeholder [i|Enter a name for this #{nounLower}...|]
          hint "A short, descriptive name. Staff and reports go by this."
          value title
          required
          maxLength 200

      forM_ mUf $ \uf ->
        section "UNDERWRITING" $ do
          selectField "underwriter_id" $ do
            label "Underwriter"
            description $ do
              "Not in the list? Add it on the "
              Lucid.a_ [Lucid.href_ underwritersUrl, class_ $ base ["underline"]] "underwriters page"
              "."
            let active = uf.ufActiveUnderwriters
                showBreaks = uf.ufShowBreaksToday
            hint [i|Today: #{active} active underwriters share #{showBreaks} show breaks, at most #{underwritingDailyCap} each.|]
            required
            forM_ uf.ufUnderwriters $ \u ->
              if Just u.uwId == uf.ufSelected
                then addOptionSelected (display u.uwId) u.uwName
                else addOption (display u.uwId) u.uwName

      case mUploadUrl of
        Nothing -> pure ()
        Just uploadUrl -> section "AUDIO FILE" $ do
          stagedAudioField "audio_file" uploadUrl urls.suUploadType $ do
            label "Audio"
            hint (audioHint urls.suCategory)
            maxSize audioMaxSizeMb

      section "SCHEDULING" $ do
        dateField "starts_on" $ do
          label "First Air Date"
          hint "The first day this may air, in Pacific time."
          value startsOn
          required

        dateField "ends_on" $ do
          label "Last Air Date"
          hint "The last day this may air. Leave empty to run until you remove it."
          value endsOn

      cancelButton cancelUrl "CANCEL"
      submitButton submitLabel

-- | The hint under the audio field of an upload form.
--
-- Each category shows its own length limit. Only underwriting adds the
-- noncommercial copy rules.
audioHint :: BreakItems.Category -> Text
audioHint category =
  case category of
    BreakItems.Underwriting -> fileHint <> " " <> noncommercialRules
    BreakItems.ShowPromo -> fileHint <> " A staff member reviews each promo before it airs."
    BreakItems.Psa -> fileHint
    BreakItems.Announcement -> fileHint
  where
    maxRunSeconds = categoryMaxSeconds category

    fileHint =
      [i|Upload an MP3. Maximum #{audioMaxSizeMb}MB and #{maxRunSeconds} seconds.|]

    noncommercialRules =
      "Noncommercial rules apply. No call to action, no price or discount, no quality or comparison claim, and no inducement to buy. A staff member reviews the copy before it airs."

--------------------------------------------------------------------------------
-- Review Status

-- | The review status of a show promo as a badge. The caller gives the text,
-- because a host and a staff member read different words for the same status.
reviewStatusBadge ::
  BreakItems.ReviewStatus ->
  -- | The text of the badge
  Text ->
  Lucid.Html ()
reviewStatusBadge status text = Badge.badge Badge.Regular tone (Lucid.toHtml text)
  where
    tone :: Badge.Tone
    tone = case status of
      BreakItems.Pending -> Badge.Warning
      BreakItems.Approved -> Badge.Success
      BreakItems.Rejected -> Badge.Error

--------------------------------------------------------------------------------
-- Formatting

-- | Render a length in seconds as @m:ss@, or as @Ns@ under a minute.
formatDuration :: Int64 -> Text
formatDuration secs
  | secs < 60 = Text.pack (show secs) <> "s"
  | otherwise =
      let (m, s) = secs `divMod` 60
       in Text.pack (show m) <> ":" <> Text.justifyRight 2 '0' (Text.pack (show s))

-- | Render an on-air range, leaving an open end open.
formatRange :: Day -> Maybe Day -> Text
formatRange startsOn Nothing = formatDate startsOn <> " onward"
formatRange startsOn (Just endsOn)
  | startsOn == endsOn = formatDate startsOn
  | otherwise = formatDate startsOn <> " to " <> formatDate endsOn

-- | @YYYY-MM-DD@, which is what a date input reads and writes.
formatDay :: Day -> Text
formatDay = Text.pack . formatTime defaultTimeLocale "%Y-%m-%d"
