{-# LANGUAGE QuasiQuotes #-}

-- | Render tests for the dashboard frame.
--
-- Each test renders the frame for one 'ShowContext' and checks the HTML.
module Component.DashboardFrameSpec (spec) where

--------------------------------------------------------------------------------

import API.Links (dashboardEphemeralUploadsLinks, dashboardLinks, rootLink)
import API.Types (DashboardEphemeralUploadsRoutes (..), DashboardRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import App.Dashboard.ShowContext (ShowContext (..), ShowSection (..))
import Component.Banner (BannerType (..))
import Component.Column qualified as Column
import Component.DashboardFrame (DashboardNav (..), sectionUrl)
import Component.DashboardFrame qualified as DashboardFrame
import Component.Flash (FlashMessage (..))
import Component.Frame qualified as Frame
import Component.TopBar qualified as TopBar
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LText
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.FullName (mkFullNameUnsafe)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.DashboardFrame" $ do
  describe "NoShow" $ do
    it "links each My Show item to the current show route" $ do
      let html = renderFrame NoShow NavEvents
      html `shouldSatisfy` Text.isInfixOf (currentShowHref SectionEpisodes)
      html `shouldSatisfy` Text.isInfixOf (currentShowHref SectionPromos)
      html `shouldSatisfy` Text.isInfixOf (currentShowHref SectionSettings)

    it "has no show selector" $ do
      let html = renderFrame NoShow NavEvents
      html `shouldNotSatisfy` Text.isInfixOf "id=\"show-selector\""

    it "has no cookie script" $ do
      let html = renderFrame NoShow NavEvents
      html `shouldNotSatisfy` Text.isInfixOf "dashboard_show"

    it "has no disabled navigation item" $ do
      -- The Tailwind safelist in the head names the class too, so look only
      -- at the body.
      let body = snd . Text.breakOn "<body" $ renderFrame NoShow NavEpisodes
      body `shouldNotSatisfy` Text.isInfixOf "cursor-not-allowed"

  describe "ForShow" $ do
    it "shows the selector with the current show selected on a show page" $ do
      let html = renderFrame (ForShow showB [showA, showB]) NavEpisodes
      html `shouldSatisfy` Text.isInfixOf "id=\"show-selector\""
      html `shouldSatisfy` Text.isInfixOf (showHref SectionEpisodes showB)
      html `shouldSatisfy` Text.isInfixOf "dashboard_show"
      optionTag "show-b" html `shouldSatisfy` Text.isInfixOf "selected"
      optionTag "show-a" html `shouldNotSatisfy` Text.isInfixOf "selected"

    it "adds a current show that is not in the list and selects it" $ do
      let showC = sampleShow 3 "Show C" (Slug "show-c")
          html = renderFrame (ForShow showC [showA, showB]) NavEpisodes
      optionTag "show-c" html `shouldSatisfy` Text.isInfixOf "selected"
      optionTag "show-a" html `shouldNotSatisfy` Text.isInfixOf "selected"
      optionTag "show-b" html `shouldNotSatisfy` Text.isInfixOf "selected"

    it "shows the title of a current show when the list is empty" $ do
      let html = renderFrame (ForShow showA []) NavEpisodes
      html `shouldSatisfy` Text.isInfixOf "Show A"

    it "hides the selector on a page that is not about a show" $ do
      let html = renderFrame (ForShow showA [showA]) NavShows
      html `shouldNotSatisfy` Text.isInfixOf "id=\"show-selector\""
      html `shouldSatisfy` Text.isInfixOf "dashboard_show"
      html `shouldSatisfy` Text.isInfixOf (showHref SectionSettings showA)

    it "keeps a hostile slug inside the cookie script" $ do
      let hostileShow = sampleShow 3 "Hostile" (Slug "x\"</script><b>")
          html = renderFrame (ForShow hostileShow [hostileShow]) NavShows
      html `shouldSatisfy` Text.isInfixOf "dashboard_show"
      html `shouldSatisfy` Text.isInfixOf "<\\/script><b>"
      html `shouldNotSatisfy` Text.isInfixOf "</script><b>"

    it "has the frame ids and no out-of-band attribute on a full page" $ do
      let html = renderFrame NoShow NavEvents
      html `shouldSatisfy` Text.isInfixOf "id=\"dashboard-nav\""
      html `shouldSatisfy` Text.isInfixOf "id=\"dashboard-top-bar\""
      html `shouldNotSatisfy` Text.isInfixOf "hx-swap-oob"

  describe "top bar" $ do
    it "is on a page that supplies no top bar content" $ do
      let bar = topBarPart (renderFrame NoShow NavEvents)
      bar `shouldSatisfy` Text.isInfixOf "Back to Site"

    it "has the show selector on a show page" $
      topBarPart (renderFrame (ForShow showB [showA, showB]) NavEpisodes)
        `shouldSatisfy` Text.isInfixOf "id=\"show-selector\""

    it "has the content of the page between the selector and the Back to Site link" $ do
      let bar = topBarPart (renderHtmxResponse (ForShow showB [showA, showB]) NavEpisodes)
          position needle = Text.length . fst $ Text.breakOn needle bar
      position "id=\"show-selector\"" `shouldSatisfy` (< position "the leading part")
      position "the leading part" `shouldSatisfy` (< position "the trailing part")
      position "the trailing part" `shouldSatisfy` (< position "Back to Site")

    it "keeps the content of the page out of the body" $ do
      let html = renderHtmxResponse NoShow NavEvents
          (beforeBar, _bar) = Text.breakOn "id=\"dashboard-top-bar\"" html
      beforeBar `shouldSatisfy` Text.isInfixOf "<p>content</p>"
      beforeBar `shouldNotSatisfy` Text.isInfixOf "the leading part"

    it "has a divider only between the selector and the content of the page" $ do
      topBarPart (renderHtmxResponse (ForShow showB [showA, showB]) NavEpisodes)
        `shouldSatisfy` Text.isInfixOf "border-l"
      topBarPart (renderHtmxResponse NoShow NavEvents)
        `shouldNotSatisfy` Text.isInfixOf "border-l"

    it "gives the selector the box of the other top bar controls" $ do
      let tag = openingTag "<select id=\"show-selector\"" (renderFrame (ForShow showB [showA, showB]) NavEpisodes)
      filter (\c -> not (Text.isInfixOf c tag)) TopBar.controlClasses `shouldBe` []
      tag `shouldNotSatisfy` Text.isInfixOf "theme-bg-inverse"

    it "has no selector and no Back to Site link in the sidebar" $ do
      let sidebar = sidebarPart (renderFrame (ForShow showB [showA, showB]) NavEpisodes)
      sidebar `shouldNotSatisfy` Text.isInfixOf "id=\"show-selector\""
      sidebar `shouldNotSatisfy` Text.isInfixOf "Back to Site"

  describe "sidebar groups" $ do
    let sidebarFor role =
          sidebarPart . LText.toStrict . Lucid.renderText $
            DashboardFrame.template Nothing sampleUserMetadata {UserMetadata.mUserRole = role} Nothing NoShow NavEvents (Dashboard.page mempty mempty)
        -- The labels of the groups and of the items, from top to bottom. A
        -- group label is the text of a @span@, and an item label is the text
        -- of a link.
        labelsOf =
          map (Text.takeWhileEnd (/= '>'))
            . init
            . Text.splitOn "</a>"
            . Text.replace "</span>" "</a>"
            . fst
            . Text.breakOn "</nav>"
            . snd
            . Text.breakOn "<nav"
        host = sidebarFor UserMetadata.Host
        staff = sidebarFor UserMetadata.Staff
        admin = sidebarFor UserMetadata.Admin

    it "shows a host the items of the show, then the air break items that a host can add" $
      labelsOf host
        `shouldBe` ["My Show", "Episodes", "Promos", "Show Settings", "Air Breaks", "Station IDs", "Ephemeral"]

    it "shows an admin each group by subject, with each item one time" $
      labelsOf admin
        `shouldBe` [ "My Show",
                     "Episodes",
                     "Promos",
                     "Show Settings",
                     "Air Breaks",
                     "Station IDs",
                     "Ephemeral",
                     "PSAs",
                     "Announcements",
                     "Show Promos",
                     "Underwriting",
                     "Underwriters",
                     "Underwriting Delivery",
                     "Stream",
                     "Timeline",
                     "Missing Episodes",
                     "Status",
                     "Analytics",
                     "Content",
                     "Shows",
                     "Station Blog",
                     "Events",
                     "Site Pages",
                     "People",
                     "Users",
                     "Invitations",
                     "Newsletter",
                     "Email Sends",
                     "Store",
                     "Products",
                     "Orders",
                     "Store Settings"
                   ]

    it "links the Status item to the stream status page" $ do
      admin `shouldSatisfy` Text.isInfixOf "href=\"/dashboard/stream-status\""
      admin `shouldNotSatisfy` Text.isInfixOf "stream-settings"

    it "hides the admin items from staff" $
      filter (`notElem` labelsOf staff) (labelsOf admin)
        `shouldBe` ["Status", "Analytics", "Email Sends", "Store Settings"]

  describe "sidebar colors" $ do
    it "uses the inverse text color only on the active item" $ do
      let sidebar = sidebarPart (renderFrame NoShow NavEpisodes)
      Text.count "text-[var(--theme-fg-inverse)]" sidebar `shouldBe` 1

    it "has no inverse text color on the Profile page" $
      sidebarPart (renderFrame NoShow NavProfile)
        `shouldNotSatisfy` Text.isInfixOf "text-[var(--theme-fg-inverse)]"

  describe "sidebar links" $ do
    it "swaps the main content from a My Show item" $ do
      let tag = anchorTag (showHref SectionEpisodes showA) (renderFrame (ForShow showA [showA]) NavEvents)
      tag `shouldSatisfy` Text.isInfixOf [i|hx-get="/#{sectionUrl SectionEpisodes showA}"|]
      tag `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      tag `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

    it "swaps the main content from the current show route" $ do
      let tag = anchorTag (currentShowHref SectionEpisodes) (renderFrame NoShow NavEvents)
      tag `shouldSatisfy` Text.isInfixOf "hx-get="
      tag `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      tag `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

    it "swaps the main content from a staff item" $ do
      let ephemeralUrl = rootLink (dashboardEphemeralUploadsLinks.list Nothing)
          tag = anchorTag [i|href="#{ephemeralUrl}"|] (renderFrame NoShow NavEvents)
      tag `shouldSatisfy` Text.isInfixOf "hx-get="
      tag `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      tag `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

    it "swaps the main content from the profile settings link" $ do
      let settingsUrl = rootLink dashboardLinks.profileEditGet
          tag = anchorTag [i|href="#{settingsUrl}"|] (renderFrame NoShow NavEvents)
      tag `shouldSatisfy` Text.isInfixOf "hx-get="
      tag `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      tag `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

    it "starts the new page at the top of the window" $ do
      let ephemeralUrl = rootLink (dashboardEphemeralUploadsLinks.list Nothing)
          tag = anchorTag [i|href="#{ephemeralUrl}"|] (renderFrame NoShow NavEvents)
      tag `shouldSatisfy` Text.isInfixOf "hx-swap=\"innerHTML show:window:top\""
      DashboardFrame.pageSwap `shouldBe` "innerHTML show:window:top"

  describe "show selector" $ do
    it "starts an HTMX request and does not set the location" $ do
      let html = renderFrame (ForShow showA [showA, showB]) NavEpisodes
          tag = openingTag "<select id=\"show-selector\"" html
      tag `shouldNotSatisfy` Text.isInfixOf "window.location"
      tag `shouldSatisfy` Text.isInfixOf "htmx.ajax"
      tag `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
      tag `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

    it "has no name, so HTMX keeps its value out of the request URL" $ do
      let html = renderFrame (ForShow showA [showA, showB]) NavEpisodes
      openingTag "<select id=\"show-selector\"" html
        `shouldNotSatisfy` Text.isInfixOf " name="

    it "starts the new page at the top of the window" $ do
      let html = renderFrame (ForShow showA [showA, showB]) NavEpisodes
      openingTag "<select id=\"show-selector\"" html
        `shouldSatisfy` Text.isInfixOf "hx-swap=\"innerHTML show:window:top\""

    it "goes back to the show of the page when its request does not succeed" $ do
      let html = renderFrame (ForShow showA [showA, showB]) NavEpisodes
          tag = openingTag "<select id=\"show-selector\"" html
      tag `shouldSatisfy` Text.isInfixOf "hx-on::after-request="
      tag `shouldSatisfy` Text.isInfixOf "option[selected]"

  describe "page requests" $ do
    it "loads the script that aborts an older page request" $ do
      let (headHtml, _body) = Text.breakOn "</head>" (renderFrame NoShow NavEvents)
      headHtml `shouldSatisfy` Text.isInfixOf "htmx:beforeSend"

    it "has no hx-sync attribute, because the script covers all page requests" $
      renderFrame (ForShow showA [showA, showB]) NavEpisodes
        `shouldNotSatisfy` Text.isInfixOf "hx-sync"

  describe "banner" $ do
    it "loads the script that clears the banner on a page change" $ do
      let (headHtml, _body) = Text.breakOn "</head>" (renderFrame NoShow NavEvents)
      headHtml `shouldSatisfy` Text.isInfixOf "htmx:beforeRequest"

    it "renders the flash message in the banner container" $
      bannerContainerContent (renderFrameWithFlash (Just created) NoShow NavEvents)
        `shouldSatisfy` (\content -> Text.isInfixOf "Created" content && Text.isInfixOf "Item created successfully." content)

    it "renders no banner in the banner container with no flash message" $
      bannerContainerContent (renderFrame NoShow NavEvents) `shouldNotSatisfy` Text.isInfixOf "data-banner"

    it "has a banner template for each banner type" $ do
      let html = renderFrame NoShow NavEvents
          hasTemplate name = Text.isInfixOf [i|id="banner-template-#{name}"|] html
      filter (not . hasTemplate) ["success", "error", "warning", "info" :: Text]
        `shouldBe` []

    it "does not read the flash cookie in the browser" $
      renderFrame NoShow NavEvents `shouldNotSatisfy` Text.isInfixOf "_flash"

  describe "browser history" $ do
    it "keeps the pages out of the HTMX history cache" $
      openingTag "<body" (renderFrame NoShow NavEvents)
        `shouldSatisfy` Text.isInfixOf "hx-history=\"false\""

    it "tells HTMX to load the page again when the history cache has no page" $ do
      let html = renderFrame NoShow NavEvents
      openingTag "<meta name=\"htmx-config\"" html
        `shouldSatisfy` Text.isInfixOf "refreshOnHistoryMiss"

    it "removes the snapshots that an older dashboard saved" $ do
      let (headHtml, _body) = Text.breakOn "</head>" (renderFrame NoShow NavEvents)
      headHtml `shouldSatisfy` Text.isInfixOf "localStorage.removeItem('htmx-history-cache')"

  describe "the width of a page" $ do
    let wide = Dashboard.page mempty (Lucid.p_ "content")
        narrowColumn = LText.toStrict (Lucid.renderText (Column.column Column.Narrow (Lucid.p_ "content")))
        frameOf = LText.toStrict . Lucid.renderText . DashboardFrame.template Nothing sampleUserMetadata Nothing NoShow NavEvents
        swapOf = LText.toStrict . Lucid.renderText . DashboardFrame.htmxResponse sampleUserMetadata NoShow NavEvents

    it "puts the body of a narrow page in the narrow column, in the frame and in a swap" $ do
      frameOf (Dashboard.narrow wide) `shouldSatisfy` Text.isInfixOf narrowColumn
      swapOf (Dashboard.narrow wide) `shouldSatisfy` Text.isInfixOf narrowColumn

    it "gives the body of a wide page the full width" $ do
      frameOf wide `shouldNotSatisfy` Text.isInfixOf narrowColumn
      swapOf wide `shouldNotSatisfy` Text.isInfixOf narrowColumn
      frameOf wide `shouldSatisfy` Text.isInfixOf "id=\"main-content\"><p>content</p></main>"

    it "sets no maximum width on the main element, so a swap can change the width" $
      openingTag "<main" (frameOf wide) `shouldNotSatisfy` Text.isInfixOf "max-w-"

  describe "notifications" $ do
    let frameFor meta =
          LText.toStrict . Lucid.renderText $
            DashboardFrame.template Nothing meta Nothing NoShow NavEvents (Dashboard.page mempty mempty)
        userMeta = sampleUserMetadata {UserMetadata.mUserRole = UserMetadata.User}
        suspendedHost = sampleUserMetadata {UserMetadata.mSuspensionStatus = UserMetadata.Suspended}

    it "the top bar of a Host has the notification link before Back to Site" $ do
      let bar = topBarPart (renderFrame NoShow NavEvents)
          wrapper = openingTag "<div id=\"notification-link\"" bar
          position needle = Text.length . fst $ Text.breakOn needle bar
      wrapper `shouldSatisfy` Text.isInfixOf "hx-get=\"/dashboard/notifications/status\""
      wrapper `shouldSatisfy` Text.isInfixOf "hx-trigger=\"load, every 60s, notifications-changed from:body\""
      wrapper `shouldSatisfy` Text.isInfixOf "hx-swap=\"innerHTML\""
      wrapper `shouldSatisfy` Text.isInfixOf "hx-target=\"this\""
      wrapper `shouldSatisfy` Text.isInfixOf "data-quiet"
      position "id=\"notification-link\"" `shouldSatisfy` (< position "Back to Site")
      bar `shouldSatisfy` Text.isInfixOf "hx-get=\"/dashboard/notifications\""

    it "the top bar of a user with the role User has no notification link" $
      topBarPart (frameFor userMeta) `shouldNotSatisfy` Text.isInfixOf "notification-link"

    it "the top bar of a suspended Host has no notification link" $
      topBarPart (frameFor suspendedHost) `shouldNotSatisfy` Text.isInfixOf "notification-link"

    it "the frame of a Host has the floats element inside the banner container" $
      bannerContainerContent (renderFrame NoShow NavEvents)
        `shouldSatisfy` Text.isInfixOf "id=\"notification-floats\""

    it "the frame of a user with the role User has no floats element" $ do
      frameFor userMeta `shouldNotSatisfy` Text.isInfixOf "id=\"notification-floats\""
      bannerContainerContent (frameFor userMeta) `shouldBe` ""
      frameFor suspendedHost `shouldNotSatisfy` Text.isInfixOf "id=\"notification-floats\""

    it "the out of band top bar of an HTMX response has the notification link too" $
      topBarPart (renderHtmxResponse NoShow NavEvents)
        `shouldSatisfy` Text.isInfixOf "id=\"notification-link\""

  describe "Frame scripts" $ do
    it "the error banner script skips an element with data-quiet" $
      Frame.htmxErrorBannerScript `shouldSatisfy` Text.isInfixOf "data-quiet"

    it "the clear script removes only the banners" $ do
      Frame.clearBannerOnNavScript `shouldSatisfy` Text.isInfixOf "[data-banner]"
      Frame.clearBannerOnNavScript `shouldNotSatisfy` Text.isInfixOf "innerHTML = ''"

  describe "htmxResponse" $ do
    it "puts the cookie script before the content of a show page" $ do
      let html = renderHtmxResponse (ForShow showA [showA]) NavEpisodes
          (beforeContent, _content) = Text.breakOn "<p>content</p>" html
      beforeContent `shouldSatisfy` Text.isInfixOf "dashboard_show"
      beforeContent `shouldSatisfy` Text.isInfixOf "show-a"

    it "has no cookie script for a page that is not about a show" $
      renderHtmxResponse NoShow NavEvents
        `shouldNotSatisfy` Text.isInfixOf "dashboard_show"

    it "has the content" $
      renderHtmxResponse NoShow NavEvents
        `shouldSatisfy` Text.isInfixOf "<p>content</p>"

    it "sends the sidebar navigation out of band and keeps the element" $
      openingTag "<nav id=\"dashboard-nav\"" (renderHtmxResponse NoShow NavEvents)
        `shouldSatisfy` Text.isInfixOf "hx-swap-oob=\"innerHTML\""

    it "sends the top bar out of band" $
      openingTag "<header id=\"dashboard-top-bar\"" (renderHtmxResponse NoShow NavEvents)
        `shouldSatisfy` Text.isInfixOf "hx-swap-oob=\"true\""

    it "has no document head" $
      renderHtmxResponse NoShow NavEvents
        `shouldNotSatisfy` Text.isInfixOf "<head>"

    it "selects a show that the user does not host" $ do
      let showC = sampleShow 3 "Show C" (Slug "show-c")
          html = renderHtmxResponse (ForShow showC [showA, showB]) NavEpisodes
      optionTag "show-c" html `shouldSatisfy` Text.isInfixOf "selected"

    it "keeps a hostile slug inside the cookie script" $ do
      let hostileShow = sampleShow 3 "Hostile" (Slug "x\"</script><b>")
          html = renderHtmxResponse (ForShow hostileShow []) NavEpisodes
      html `shouldNotSatisfy` Text.isInfixOf "</script><b>"

--------------------------------------------------------------------------------

-- | Render the HTMX response of a page.
renderHtmxResponse :: ShowContext -> DashboardNav -> Text
renderHtmxResponse showContext activeNav =
  LText.toStrict . Lucid.renderText $
    DashboardFrame.htmxResponse
      sampleUserMetadata
      showContext
      activeNav
      ( Dashboard.page
          (Dashboard.TopBar (Lucid.span_ "the leading part") (Lucid.span_ "the trailing part"))
          (Lucid.p_ "content")
      )

-- | The top bar: the text from the @header@ element to its end tag.
topBarPart :: Text -> Text
topBarPart = fst . Text.breakOn "</header>" . snd . Text.breakOn "id=\"dashboard-top-bar\""

-- | The sidebar: the text from the @aside@ element to its end tag.
sidebarPart :: Text -> Text
sidebarPart = fst . Text.breakOn "</aside>" . snd . Text.breakOn "<aside"

-- | Render the frame with the given context and active item.
renderFrame :: ShowContext -> DashboardNav -> Text
renderFrame = renderFrameWithFlash Nothing

-- | 'renderFrame' for a request with a flash message.
renderFrameWithFlash :: Maybe FlashMessage -> ShowContext -> DashboardNav -> Text
renderFrameWithFlash mFlash showContext activeNav =
  LText.toStrict $ Lucid.renderText frame
  where
    frame =
      DashboardFrame.template
        Nothing
        sampleUserMetadata
        mFlash
        showContext
        activeNav
        (Dashboard.page mempty mempty)

-- | A flash message.
created :: FlashMessage
created = FlashMessage Success "Created" "Item created successfully."

-- | The HTML inside the banner container of a frame. In the frame, the
-- container closes right before the main element.
bannerContainerContent :: Text -> Text
bannerContainerContent html =
  fst (Text.breakOn "</div><main" afterOpeningTag)
  where
    afterId = snd (Text.breakOn "id=\"banner-container\"" html)
    afterOpeningTag = Text.drop 1 (Text.dropWhile (/= '>') afterId)

-- | The @href@ attribute of the current show route for a section.
currentShowHref :: ShowSection -> Text
currentShowHref section =
  [i|href="#{currentShowUrl}"|]
  where
    currentShowUrl = rootLink (dashboardLinks.currentShow section)

-- | The @href@ attribute of a section page for one show.
showHref :: ShowSection -> Shows.Model -> Text
showHref section showModel =
  [i|href="/#{sectionUrl section showModel}"|]

-- | The opening tag of the selector option whose value is the slug.
optionTag :: Text -> Text -> Text
optionTag slugValue = openingTag [i|<option value="#{slugValue}"|]

-- | The opening tag of the first @a@ element with the given @href@ attribute.
anchorTag :: Text -> Text -> Text
anchorTag hrefAttr = openingTag [i|<a #{hrefAttr}|]

-- | The first opening tag that starts with the given text. It is empty when
-- the HTML has no such tag.
openingTag :: Text -> Text -> Text
openingTag tagStart html =
  Text.takeWhile (/= '>') afterStart
  where
    (_before, afterStart) = Text.breakOn tagStart html

--------------------------------------------------------------------------------

showA :: Shows.Model
showA = sampleShow 1 "Show A" (Slug "show-a")

showB :: Shows.Model
showB = sampleShow 2 "Show B" (Slug "show-b")

sampleShow :: Int64 -> Text -> Slug -> Shows.Model
sampleShow showId title slug =
  Shows.Show
    { Shows.id = Shows.Id showId,
      Shows.title = title,
      Shows.slug = slug,
      Shows.description = Nothing,
      Shows.logoUrl = Nothing,
      Shows.status = Shows.Active,
      Shows.createdAt = sampleTime,
      Shows.updatedAt = sampleTime,
      Shows.deletedAt = Nothing
    }

sampleUserMetadata :: UserMetadata.Model
sampleUserMetadata =
  UserMetadata.Model
    { UserMetadata.mId = UserMetadata.Id 1,
      UserMetadata.mUserId = User.Id 1,
      UserMetadata.mDisplayName = mkDisplayNameUnsafe "Test Host",
      UserMetadata.mFullName = mkFullNameUnsafe "Test Host",
      UserMetadata.mAvatarUrl = Nothing,
      UserMetadata.mUserRole = UserMetadata.Host,
      UserMetadata.mColorScheme = UserMetadata.Automatic,
      UserMetadata.mTheme = UserMetadata.DefaultTheme,
      UserMetadata.mSuspensionStatus = UserMetadata.NotSuspended
    }

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 1 1) 0
