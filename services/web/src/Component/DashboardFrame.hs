{-# LANGUAGE QuasiQuotes #-}

module Component.DashboardFrame
  ( template,
    loadDashboardFrame,
    htmxResponse,
    pageSwap,
    mainContentSwap,
    mainContentLoad,
    DashboardNav (..),
    sectionUrl,
    linkContent,
  )
where

--------------------------------------------------------------------------------

import API.Links
  ( apiLinks,
    dashboardAnalyticsLinks,
    dashboardAnnouncementsLinks,
    dashboardEmailSendsLink,
    dashboardEphemeralUploadsLinks,
    dashboardEventsLinks,
    dashboardInvitationsLinks,
    dashboardLinks,
    dashboardMissingEpisodesLink,
    dashboardNewsletterSubscribersLinks,
    dashboardNotificationsLinks,
    dashboardPromosLinks,
    dashboardPsasLinks,
    dashboardShowBlogLinks,
    dashboardShowEpisodesLinks,
    dashboardShowPromosLinks,
    dashboardShowsLinks,
    dashboardSitePagesLinks,
    dashboardStationBlogLinks,
    dashboardStationIdsLinks,
    dashboardStoreOrdersLinks,
    dashboardStoreProductsLinks,
    dashboardStoreSettingsLinks,
    dashboardStreamStatusLinks,
    dashboardTimelineLink,
    dashboardUnderwritersLinks,
    dashboardUnderwritingLinks,
    dashboardUsersLinks,
    rootLink,
    staticAssetLink,
    userLinks,
  )
import API.Types
import App.Dashboard.Page (Page (..), TopBar (..))
import App.Dashboard.ShowContext (ShowContext (..), ShowSection (..), currentShowCookieName)
import App.Notifications (changedEvent, hasNotifications)
import Component.Badge qualified as Badge
import Component.Banner (bannerContainer, bannerTemplates, floatSlot)
import Component.Column qualified as Column
import Component.Flash (FlashMessage, renderFlash)
import Component.Frame (clearBannerOnNavScript, darkModeScript, googleAnalyticsScript, htmxErrorBannerScript, htmxIndicatorStyles, showBannerScript)
import Component.Tailwind qualified as Tailwind
import Component.TopBar qualified as TopBar
import Control.Monad (when)
import Control.Monad.Catch (MonadThrow)
import Data.Aeson qualified as Aeson
import Data.Aeson.Text qualified as Aeson
import Data.Int (Int64)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Text.Lazy qualified as LText
import Design (base, class_, class_')
import Design.FormStyles (formBuilderCSS)
import Design.Theme (getTheme, themeCSS)
import Design.Theme qualified as Theme
import Design.Tokens qualified as Tokens
import Domain.Types.GoogleAnalyticsId (GoogleAnalyticsId)
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Log qualified
import Lucid qualified
import Lucid.Alpine
import Lucid.Base qualified as LucidBase
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

rootGetUrl :: Links.URI
rootGetUrl = Links.linkURI apiLinks.rootGet

userLogoutGetUrl :: Links.URI
userLogoutGetUrl = Links.linkURI userLinks.logoutGet

dashboardProfileEditUrl :: Links.URI
dashboardProfileEditUrl = Links.linkURI dashboardLinks.profileEditGet

dashboardNotificationsGetUrl :: Links.URI
dashboardNotificationsGetUrl = Links.linkURI $ dashboardNotificationsLinks.list False Nothing

dashboardNotificationsStatusUrl :: Links.URI
dashboardNotificationsStatusUrl = Links.linkURI dashboardNotificationsLinks.status

dashboardEpisodesGetUrl :: Slug -> Links.URI
dashboardEpisodesGetUrl slug = Links.linkURI $ dashboardShowEpisodesLinks.list slug Nothing

dashboardBlogsGetUrl :: Slug -> Links.URI
dashboardBlogsGetUrl mSlug = Links.linkURI $ dashboardShowBlogLinks.list mSlug Nothing

dashboardUsersGetUrl :: Links.URI
dashboardUsersGetUrl = Links.linkURI $ dashboardUsersLinks.list Nothing Nothing Nothing Nothing

dashboardShowsGetUrl :: Links.URI
dashboardShowsGetUrl = Links.linkURI $ dashboardShowsLinks.list Nothing Nothing Nothing False

dashboardStationBlogGetUrl :: Links.URI
dashboardStationBlogGetUrl = Links.linkURI $ dashboardStationBlogLinks.list Nothing

dashboardEventsGetUrl :: Links.URI
dashboardEventsGetUrl = Links.linkURI $ dashboardEventsLinks.list Nothing

dashboardShowSettingsUrl :: Slug -> Links.URI
dashboardShowSettingsUrl slug = Links.linkURI $ dashboardShowsLinks.editGet slug

dashboardStationIdsGetUrl :: Links.URI
dashboardStationIdsGetUrl = Links.linkURI $ dashboardStationIdsLinks.list Nothing

dashboardEphemeralUploadsGetUrl :: Links.URI
dashboardEphemeralUploadsGetUrl = Links.linkURI $ dashboardEphemeralUploadsLinks.list Nothing

dashboardSitePagesGetUrl :: Links.URI
dashboardSitePagesGetUrl = Links.linkURI dashboardSitePagesLinks.list

dashboardStreamStatusGetUrl :: Links.URI
dashboardStreamStatusGetUrl = Links.linkURI dashboardStreamStatusLinks.get

dashboardMissingEpisodesGetUrl :: Links.URI
dashboardMissingEpisodesGetUrl = Links.linkURI dashboardMissingEpisodesLink

dashboardEmailSendsGetUrl :: Links.URI
dashboardEmailSendsGetUrl = Links.linkURI $ dashboardEmailSendsLink Nothing Nothing Nothing Nothing

dashboardAnalyticsGetUrl :: Links.URI
dashboardAnalyticsGetUrl = Links.linkURI $ dashboardAnalyticsLinks.get Nothing

dashboardInvitationsGetUrl :: Links.URI
dashboardInvitationsGetUrl = Links.linkURI dashboardInvitationsLinks.list

dashboardNewsletterSubscribersGetUrl :: Links.URI
dashboardNewsletterSubscribersGetUrl =
  Links.linkURI $ dashboardNewsletterSubscribersLinks.list Nothing Nothing

dashboardPsasGetUrl :: Links.URI
dashboardPsasGetUrl = Links.linkURI $ dashboardPsasLinks.list Nothing

dashboardAnnouncementsGetUrl :: Links.URI
dashboardAnnouncementsGetUrl = Links.linkURI $ dashboardAnnouncementsLinks.list Nothing

dashboardPromosGetUrl :: Links.URI
dashboardPromosGetUrl = Links.linkURI $ dashboardPromosLinks.list Nothing

dashboardShowPromosGetUrl :: Slug -> Links.URI
dashboardShowPromosGetUrl slug = Links.linkURI $ dashboardShowPromosLinks.list slug

dashboardUnderwritingGetUrl :: Links.URI
dashboardUnderwritingGetUrl = Links.linkURI $ dashboardUnderwritingLinks.list Nothing

dashboardUnderwritersGetUrl :: Links.URI
dashboardUnderwritersGetUrl = Links.linkURI dashboardUnderwritersLinks.list

dashboardUnderwritingDeliveryUrl :: Links.URI
dashboardUnderwritingDeliveryUrl = Links.linkURI $ dashboardUnderwritingLinks.delivery Nothing

dashboardTimelineUrl :: Links.URI
dashboardTimelineUrl = Links.linkURI $ dashboardTimelineLink Nothing

dashboardStoreProductsGetUrl :: Links.URI
dashboardStoreProductsGetUrl = Links.linkURI dashboardStoreProductsLinks.list

dashboardStoreOrdersGetUrl :: Links.URI
dashboardStoreOrdersGetUrl = Links.linkURI dashboardStoreOrdersLinks.list

dashboardStoreSettingsGetUrl :: Links.URI
dashboardStoreSettingsGetUrl = Links.linkURI dashboardStoreSettingsLinks.get

--------------------------------------------------------------------------------

-- | Which navigation item is currently active
data DashboardNav
  = NavEpisodes
  | NavBlog
  | NavSettings
  | -- | The profile page of the user. No sidebar item has the highlight.
    NavProfile
  | -- | The notification pages of the user. No sidebar item has the highlight.
    NavNotifications
  | NavUsers
  | NavShows
  | NavStationBlog
  | NavEvents
  | NavStationIds
  | NavEphemeralUploads
  | NavSitePages
  | NavStreamStatus
  | NavMissingEpisodes
  | NavAnalytics
  | NavEmailSends
  | NavInvitations
  | NavNewsletterSubscribers
  | NavPsas
  | NavAnnouncements
  | NavPromos
  | NavShowPromos
  | NavUnderwriting
  | NavUnderwriters
  | NavUnderwritingDelivery
  | NavTimeline
  | NavStoreProducts
  | NavStoreOrders
  | NavStoreSettings
  deriving (Eq, Show)

-- | Check if navigation requires show context
isShowScoped :: DashboardNav -> Bool
isShowScoped = \case
  NavEpisodes -> True
  NavBlog -> True
  NavSettings -> True
  NavProfile -> False
  NavNotifications -> False
  NavUsers -> False
  NavShows -> False
  NavStationBlog -> False
  NavEvents -> False
  NavStationIds -> False
  NavEphemeralUploads -> False
  NavSitePages -> False
  NavStreamStatus -> False
  NavMissingEpisodes -> False
  NavAnalytics -> False
  NavEmailSends -> False
  NavInvitations -> False
  NavNewsletterSubscribers -> False
  NavPsas -> False
  NavAnnouncements -> False
  NavPromos -> False
  NavShowPromos -> True
  NavUnderwriting -> False
  NavUnderwriters -> False
  NavUnderwritingDelivery -> False
  NavTimeline -> False
  NavStoreProducts -> False
  NavStoreOrders -> False
  NavStoreSettings -> False

-- | Where a frame part goes.
data Placement
  = -- | In the frame of a full page.
    InFrame
  | -- | In an HTMX response. It replaces the copy in the frame.
    OutOfBand
  deriving stock (Show, Eq)

-- | Dashboard frame template - full page liquid layout with sidebar
template ::
  Maybe GoogleAnalyticsId ->
  UserMetadata.Model ->
  -- | The flash message of the request
  Maybe FlashMessage ->
  ShowContext ->
  DashboardNav ->
  Page ->
  Lucid.Html ()
template mGoogleAnalyticsId userMeta mFlash showContext activeNav page =
  Lucid.doctypehtml_ $ do
    Lucid.head_ $ do
      googleAnalyticsScript mGoogleAnalyticsId
      Lucid.title_ "Dashboard | KPBJ 95.9FM"
      -- The body has no HTMX history snapshot. On a back or forward step,
      -- HTMX loads the full page again.
      Lucid.meta_ [Lucid.name_ "htmx-config", Lucid.content_ "{\"refreshOnHistoryMiss\":true}"]
      -- Theme CSS (must be before Tailwind for CSS variable availability)
      let theme = getTheme (UserMetadata.unThemeName userMeta.mTheme)
      Lucid.style_ [] (themeCSS theme)
      -- HTMX indicator CSS (hides loading indicators until request in flight)
      Lucid.style_ [] htmxIndicatorStyles
      -- Form builder semantic classes
      Lucid.style_ [] formBuilderCSS
      Lucid.link_ [Lucid.rel_ "stylesheet", Lucid.href_ "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.7.1/css/all.min.css"]
      Lucid.link_ [Lucid.rel_ "stylesheet", Lucid.href_ (rootLink $ staticAssetLink "cropper.min.css")]
      Lucid.script_ [Lucid.src_ "https://cdn.tailwindcss.com"] (mempty @Text)
      Lucid.script_ [Lucid.src_ (rootLink $ staticAssetLink "cropper.min.js")] (mempty @Text)
      Lucid.script_ [Lucid.src_ (rootLink $ staticAssetLink "htmx.min.js")] (mempty @Text)
      Lucid.script_ [Lucid.src_ (rootLink $ staticAssetLink "alpine.min.js"), Lucid.defer_ "true"] (mempty @Text)
      Tailwind.configScript
      -- Hide Alpine content that has x-cloak until Alpine starts.
      Lucid.style_ [] ("[x-cloak] { display: none !important; }" :: Text)
      Lucid.script_ [] (darkModeScript (Just userMeta.mColorScheme))
      Lucid.script_ [] showBannerScript
      Lucid.script_ [] htmxErrorBannerScript
      Lucid.script_ [] clearBannerOnNavScript
      Lucid.script_ [] abortOlderPageRequestScript
      Lucid.script_ [] removeHistoryCacheScript
      currentShowCookieTag showContext
    -- An HTMX history snapshot holds the DOM after Alpine changed it. Alpine
    -- fails when it starts on that DOM again, so HTMX saves no snapshot.
    Lucid.body_ [class_ $ base ["font-mono", Tokens.fgPrimary, Tokens.bgAlt], LucidBase.makeAttributes "hx-history" "false"] $ do
      -- Full height flex container
      Lucid.div_ [class_ $ base ["min-h-screen", "flex"]] $ do
        -- Left sidebar
        sidebar userMeta activeNav showContext
        -- Main content area
        Lucid.div_ [class_ $ base ["flex-1", "flex", "flex-col"]] $ do
          -- Top bar with the show selector, the content that the page
          -- supplies, the notification link, and the back link
          topBar InFrame userMeta activeNav showContext page.pageTopBar
          -- Banner container. It floats over the page, so its place here
          -- sets nothing on the screen. For a user who gets notifications, it
          -- also holds the floats element, below the banners.
          bannerContainer $ do
            foldMap renderFlash mFlash
            when (hasNotifications userMeta) floatSlot
          -- Main content (use same ID as main site for HTMX compatibility).
          -- The side padding is the padding of the top bar. The width of
          -- the page is on an element inside, so a swap can change it.
          Lucid.main_ [class_ $ base ["flex-1", Tokens.p8], Lucid.id_ "main-content"] (pageColumn page)
      bannerTemplates

-- | The body of a page, in the column of its width.
pageColumn :: Page -> Lucid.Html ()
pageColumn page = Column.column page.pageWidth page.pageBody

-- | A @script@ element that remembers the show of the page as the current
-- show. A page that is not about a show gets nothing.
currentShowCookieTag :: ShowContext -> Lucid.Html ()
currentShowCookieTag = \case
  NoShow -> mempty
  ForShow currentShow _ -> Lucid.script_ [] (currentShowCookieScript currentShow.slug)

-- | A script that stores the slug in the current show cookie.
--
-- The slug goes into the script as a JSON string literal. The literal
-- escapes each @</@ so that the slug cannot close the @script@ element.
currentShowCookieScript :: Slug -> Text
currentShowCookieScript slug =
  [i|document.cookie = "#{currentShowCookieName}=" + encodeURIComponent(#{slugLiteral}) + "; Path=/dashboard; Max-Age=31536000; SameSite=Lax";|]
  where
    jsonLiteral = LText.toStrict $ Aeson.encodeToLazyText (Aeson.String (display slug))
    slugLiteral = Text.replace "</" "<\\/" jsonLiteral

-- | Left sidebar with navigation
sidebar ::
  UserMetadata.Model ->
  DashboardNav ->
  ShowContext ->
  Lucid.Html ()
sidebar userMeta activeNav showContext =
  Lucid.aside_ [class_ $ base ["w-64", Theme.bgMain, "flex", "flex-col", "h-screen", "sticky", "top-0"]] $ do
    -- Logo / Brand (h-16 = 64px to align with top bar)
    Lucid.div_ [class_ $ base [Tokens.p4, "border-b", Theme.borderMuted, "shrink-0", "h-16", "flex", "flex-col", "justify-center"]] $ do
      Lucid.a_
        [ Lucid.href_ [i|/#{rootGetUrl}|],
          class_ $ base [Tokens.textLg, Theme.fgPrimary, Tokens.fontBold, Theme.hoverBg, "block"]
        ]
        "KPBJ 95.9FM"
      Lucid.span_ [class_ $ base [Tokens.textXs, Tokens.fgMuted, "block", "mt-1"]] "Dashboard"

    sidebarNav InFrame userMeta activeNav showContext
    sidebarUser userMeta

-- | The navigation of the sidebar. It scrolls when the window is short.
--
-- The out-of-band form replaces only the children of the element in the
-- frame. The element stays, so the sidebar keeps its scroll position.
sidebarNav ::
  Placement ->
  UserMetadata.Model ->
  DashboardNav ->
  ShowContext ->
  Lucid.Html ()
sidebarNav placement userMeta activeNav showContext =
  Lucid.nav_
    ( [ Lucid.id_ "dashboard-nav",
        class_ $ base ["flex-1", Tokens.p4, "overflow-y-auto"]
      ]
        <> [hxSwapOob_ "innerHTML" | placement == OutOfBand]
    )
    $ do
      -- Each group has one subject. The role of the user sets which items of
      -- a group show, so an item has one place for every role.

      -- The items of this group follow the show selector of the top bar.
      firstNavGroup "My Show" $ do
        navItem "Episodes" NavEpisodes activeNav (hostNavUrl SectionEpisodes showContext)
        navItem "Promos" NavShowPromos activeNav (hostNavUrl SectionPromos showContext)
        navItem "Show Settings" NavSettings activeNav (hostNavUrl SectionSettings showContext)

      -- The audio that the automation plays around the shows. A host can add
      -- station IDs and ephemeral audio. The other items are for staff.
      navGroup "Air Breaks" $ do
        staffNavItem "Station IDs" NavStationIds activeNav
        staffNavItem "Ephemeral" NavEphemeralUploads activeNav
        when isStaff $ do
          staffNavItem "PSAs" NavPsas activeNav
          staffNavItem "Announcements" NavAnnouncements activeNav
          staffNavItem "Show Promos" NavPromos activeNav
          staffNavItem "Underwriting" NavUnderwriting activeNav
          staffNavItem "Underwriters" NavUnderwriters activeNav
          staffNavItem "Underwriting Delivery" NavUnderwritingDelivery activeNav

      when isStaff $ do
        navGroup "Stream" $ do
          staffNavItem "Timeline" NavTimeline activeNav
          staffNavItem "Missing Episodes" NavMissingEpisodes activeNav
          when isAdmin $ do
            staffNavItem "Status" NavStreamStatus activeNav
            staffNavItem "Analytics" NavAnalytics activeNav

        navGroup "Content" $ do
          staffNavItem "Shows" NavShows activeNav
          staffNavItem "Station Blog" NavStationBlog activeNav
          staffNavItem "Events" NavEvents activeNav
          staffNavItem "Site Pages" NavSitePages activeNav

        navGroup "People" $ do
          staffNavItem "Users" NavUsers activeNav
          staffNavItem "Invitations" NavInvitations activeNav
          staffNavItem "Newsletter" NavNewsletterSubscribers activeNav
          when isAdmin $
            staffNavItem "Email Sends" NavEmailSends activeNav

        navGroup "Store" $ do
          staffNavItem "Products" NavStoreProducts activeNav
          staffNavItem "Orders" NavStoreOrders activeNav
          when isAdmin $
            staffNavItem "Store Settings" NavStoreSettings activeNav
  where
    isStaff = UserMetadata.isStaffOrHigher userMeta.mUserRole
    isAdmin = UserMetadata.isAdmin userMeta.mUserRole

-- | The first group of the sidebar navigation: a label and its items.
firstNavGroup ::
  -- | The name of the group
  Text ->
  -- | The items
  Lucid.Html () ->
  Lucid.Html ()
firstNavGroup label items = do
  Lucid.span_ [class_ $ base [Tokens.textXs, Tokens.fgMuted, "block", Tokens.px4, Tokens.mb2]] (Lucid.toHtml label)
  Lucid.ul_ [class_ $ base ["space-y-2"]] items

-- | A later group of the sidebar navigation. A line divides it from the
-- group above.
navGroup ::
  -- | The name of the group
  Text ->
  -- | The items
  Lucid.Html () ->
  Lucid.Html ()
navGroup label items =
  Lucid.div_ [class_ $ base ["border-t", Theme.borderMuted, "mt-4", "pt-4"]] $
    firstNavGroup label items

-- | The user name, the role, and the account links at the bottom of the
-- sidebar. They are always visible.
sidebarUser :: UserMetadata.Model -> Lucid.Html ()
sidebarUser userMeta =
  Lucid.div_ [class_ $ base [Tokens.p4, "border-t", Theme.borderMuted, "shrink-0", "mt-auto"]] $ do
    Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb2]] $ do
      Lucid.span_ [class_ $ base ["block", Tokens.fontBold, Tokens.fgPrimary]] $
        Lucid.toHtml userMeta.mDisplayName
      Lucid.span_ [Lucid.class_ Tokens.textXs] $
        Lucid.toHtml $
          Text.pack $
            show userMeta.mUserRole
    -- Edit Profile and Logout buttons
    Lucid.div_ [class_ $ base ["flex", "flex-col", Tokens.gap4, "mt-2"]] $ do
      Lucid.a_
        ( [Lucid.href_ [i|/#{dashboardProfileEditUrl}|], class_ $ base [Tokens.textSm, Tokens.fgMuted, "hover:text-[var(--theme-fg)]"]]
            <> mainContentSwap dashboardProfileEditUrl
        )
        "Settings"
      Lucid.a_
        [Lucid.href_ [i|/#{userLogoutGetUrl}|], class_ $ base [Tokens.textSm, Tokens.fgMuted, "hover:text-[var(--theme-fg)]"], hxGet_ [i|/#{userLogoutGetUrl}|]]
        "Logout"

-- | Show selector dropdown for top bar
--
-- A change loads the same section for the selected show. The request is an
-- HTMX request with the selector as its source, so HTMX reads the swap target
-- and the history setting from the attributes of the selector.
--
-- Staff can open a show that they do not host. The selector then gets that
-- show as its first option, so it always names the show of the page.
showSelector :: DashboardNav -> [Shows.Model] -> Shows.Model -> Lucid.Html ()
showSelector activeNav selectorShows selectedShow =
  case selectorOptions of
    [] -> mempty
    [singleShow] ->
      -- Single show - just display it as text
      TopBar.label (Lucid.toHtml singleShow.title)
    _ -> do
      -- Multiple shows - dropdown that swaps the main content
      -- The selector has no name. HTMX adds the value of a named source
      -- element to the request URL.
      TopBar.selectWith
        [ Lucid.id_ "show-selector",
          hxTarget_ "#main-content",
          hxSwap_ pageSwap,
          hxPushUrl_ "true",
          -- The browser changes the value before the request. If the request
          -- does not succeed, go back to the show of the page on screen.
          hxOnAfterRequest_ "if (!event.detail.successful) this.value = this.querySelector('option[selected]').value",
          onchange_ "htmx.ajax('GET', this.options[this.selectedIndex].dataset.url, {source: this})"
        ]
        $ mapM_ (renderShowOption activeNav selectedShow) selectorOptions
  where
    selectorOptions
      | any (\s -> s.slug == selectedShow.slug) selectorShows = selectorShows
      | otherwise = selectedShow : selectorShows

-- | Render a single show option with pre-generated URL using safe links
renderShowOption :: DashboardNav -> Shows.Model -> Shows.Model -> Lucid.Html ()
renderShowOption activeNav selectedShow showModel = do
  let isSelected = Shows.slug selectedShow == Shows.slug showModel
      showSlug = Shows.slug showModel
      showTitle = Shows.title showModel
      -- Generate URL using safe links - stays on same nav but changes show
      url = navUrl activeNav (Just showModel)
      urlAttr = maybe "" (\u -> [i|/#{u}|]) url
  Lucid.option_
    ( [ Lucid.value_ (display showSlug),
        Lucid.data_ "url" urlAttr
      ]
        <> [Lucid.selected_ "selected" | isSelected]
    )
    (Lucid.toHtml showTitle)

-- | Navigation item with server-rendered active state
navItem :: Text -> DashboardNav -> DashboardNav -> Links.URI -> Lucid.Html ()
navItem label nav activeNav = navLink label (nav == activeNav)

-- | A sidebar link. It swaps the main content and pushes the URL.
--
-- The HTMX response brings the sidebar navigation out of band, so the active
-- item is correct after the swap.
navLink ::
  -- | Label
  Text ->
  -- | Is this the active item?
  Bool ->
  Links.URI ->
  Lucid.Html ()
navLink label isActive url =
  Lucid.li_ $
    Lucid.a_
      ([Lucid.href_ [i|/#{url}|], Lucid.class_ classes] <> mainContentSwap url)
      (Lucid.toHtml label)
  where
    baseClasses = class_' $ base ["block", Tokens.px4, Tokens.py2, Tokens.textSm, Tokens.fontBold, "transition-colors"]
    activeClasses = class_' $ base [Tokens.bgInverse, Tokens.fgInverse]
    inactiveClasses = class_' $ base [Tokens.fgMuted, "hover:text-[var(--theme-fg)]", Tokens.hoverBg]
    classes = baseClasses <> " " <> if isActive then activeClasses else inactiveClasses

-- | The HTMX attributes of a link that swaps the main content and pushes the
-- URL to the browser history. The new page starts at the top of the window.
mainContentSwap :: Links.URI -> [Lucid.Attributes]
mainContentSwap url = mainContentLoad url <> [hxPushUrl_ "true"]

-- | The HTMX attributes of a link that swaps the main content and does not
-- change the browser history. Use it for a link to the page on screen, for
-- example a refresh link. The new page starts at the top of the window.
mainContentLoad :: Links.URI -> [Lucid.Attributes]
mainContentLoad url =
  [ hxGet_ [i|/#{url}|],
    hxTarget_ "#main-content",
    hxSwap_ pageSwap
  ]

-- | JavaScript that removes the HTMX history cache from the browser.
--
-- The dashboard saves no snapshot, but an older version of the dashboard did.
-- HTMX restores a snapshot that it finds, and the page then has old HTML. The
-- public site shares the cache, so it also loses its snapshots. It gets those
-- pages from the server on a back step.
removeHistoryCacheScript :: Text
removeHistoryCacheScript =
  "try { localStorage.removeItem('htmx-history-cache'); } catch (e) {}"

-- | JavaScript that aborts an older page request when a new one starts.
--
-- A page request is a GET request with the target @#main-content@. Without
-- this script, a slow response can replace a newer page. The script covers
-- each element that makes a page request, and the request of an
-- @HX-Location@ header, so no element needs @hx-sync@.
abortOlderPageRequestScript :: Text
abortOlderPageRequestScript =
  [i|
    (function() {
      let pageXhr = null;
      document.addEventListener('htmx:beforeSend', function(event) {
        const detail = event.detail;
        if (detail.requestConfig.verb !== 'get') return;
        if (!detail.target || detail.target.id !== 'main-content') return;
        if (pageXhr) pageXhr.abort();
        pageXhr = detail.xhr;
      });
      document.addEventListener('htmx:afterRequest', function(event) {
        if (event.detail.xhr === pageXhr) pageXhr = null;
      });
    })();
  |]

-- | The swap specification of a page change from the sidebar. The new page
-- starts at the top of the window.
pageSwap :: Text
pageSwap = "innerHTML show:window:top"

-- | URL of a My Show navigation item.
--
-- A page for a show links to the section of that show. A page that is not
-- about a show links to the route that finds the current show.
hostNavUrl :: ShowSection -> ShowContext -> Links.URI
hostNavUrl section = \case
  NoShow -> Links.linkURI $ dashboardLinks.currentShow section
  ForShow currentShow _ -> sectionUrl section currentShow

-- | The page of a section for one show.
sectionUrl :: ShowSection -> Shows.Model -> Links.URI
sectionUrl section showModel = case section of
  SectionEpisodes -> dashboardEpisodesGetUrl showModel.slug
  SectionPromos -> dashboardShowPromosGetUrl showModel.slug
  SectionSettings -> dashboardShowSettingsUrl showModel.slug

-- | Staff navigation item. It does not need a show.
staffNavItem :: Text -> DashboardNav -> DashboardNav -> Lucid.Html ()
staffNavItem label nav activeNav =
  foldMap (navLink label (nav == activeNav)) (staffNavUrl nav)

-- | Get URL for staff navigation item (no show context)
staffNavUrl :: DashboardNav -> Maybe Links.URI
staffNavUrl = \case
  NavUsers -> Just dashboardUsersGetUrl
  NavShows -> Just dashboardShowsGetUrl
  NavStationBlog -> Just dashboardStationBlogGetUrl
  NavEvents -> Just dashboardEventsGetUrl
  NavStationIds -> Just dashboardStationIdsGetUrl
  NavEphemeralUploads -> Just dashboardEphemeralUploadsGetUrl
  NavSitePages -> Just dashboardSitePagesGetUrl
  NavStreamStatus -> Just dashboardStreamStatusGetUrl
  NavMissingEpisodes -> Just dashboardMissingEpisodesGetUrl
  NavAnalytics -> Just dashboardAnalyticsGetUrl
  NavEmailSends -> Just dashboardEmailSendsGetUrl
  NavInvitations -> Just dashboardInvitationsGetUrl
  NavNewsletterSubscribers -> Just dashboardNewsletterSubscribersGetUrl
  NavPsas -> Just dashboardPsasGetUrl
  NavAnnouncements -> Just dashboardAnnouncementsGetUrl
  NavPromos -> Just dashboardPromosGetUrl
  NavUnderwriting -> Just dashboardUnderwritingGetUrl
  NavUnderwriters -> Just dashboardUnderwritersGetUrl
  NavUnderwritingDelivery -> Just dashboardUnderwritingDeliveryUrl
  NavTimeline -> Just dashboardTimelineUrl
  NavStoreProducts -> Just dashboardStoreProductsGetUrl
  NavStoreOrders -> Just dashboardStoreOrdersGetUrl
  NavStoreSettings -> Just dashboardStoreSettingsGetUrl
  other -> navUrl other Nothing

-- | Get URL for navigation item
-- Episodes requires a show slug in the path, Blog uses query param
-- Returns Nothing if a required show is not provided
navUrl :: DashboardNav -> Maybe Shows.Model -> Maybe Links.URI
navUrl nav mShow =
  let mSlug = Shows.slug <$> mShow
   in case nav of
        NavEpisodes -> dashboardEpisodesGetUrl <$> mSlug
        NavBlog -> dashboardBlogsGetUrl <$> mSlug
        NavSettings -> dashboardShowSettingsUrl <$> mSlug
        NavProfile -> Just dashboardProfileEditUrl
        NavNotifications -> Just dashboardNotificationsGetUrl
        NavUsers -> Just dashboardUsersGetUrl
        NavShows -> Just dashboardShowsGetUrl
        NavStationBlog -> Just dashboardStationBlogGetUrl
        NavEvents -> Just dashboardEventsGetUrl
        NavStationIds -> Just dashboardStationIdsGetUrl
        NavEphemeralUploads -> Just dashboardEphemeralUploadsGetUrl
        NavSitePages -> Just dashboardSitePagesGetUrl
        NavStreamStatus -> Just dashboardStreamStatusGetUrl
        NavMissingEpisodes -> Just dashboardMissingEpisodesGetUrl
        NavAnalytics -> Just dashboardAnalyticsGetUrl
        NavEmailSends -> Just dashboardEmailSendsGetUrl
        NavInvitations -> Just dashboardInvitationsGetUrl
        NavNewsletterSubscribers -> Just dashboardNewsletterSubscribersGetUrl
        NavPsas -> Just dashboardPsasGetUrl
        NavAnnouncements -> Just dashboardAnnouncementsGetUrl
        NavPromos -> Just dashboardPromosGetUrl
        NavShowPromos -> dashboardShowPromosGetUrl <$> mSlug
        NavUnderwriting -> Just dashboardUnderwritingGetUrl
        NavUnderwriters -> Just dashboardUnderwritersGetUrl
        NavUnderwritingDelivery -> Just dashboardUnderwritingDeliveryUrl
        NavTimeline -> Just dashboardTimelineUrl
        NavStoreProducts -> Just dashboardStoreProductsGetUrl
        NavStoreOrders -> Just dashboardStoreOrdersGetUrl
        NavStoreSettings -> Just dashboardStoreSettingsGetUrl

-- | The top bar. It is on every page.
--
-- The frame supplies the show selector, the notification link, and the back
-- link. The page supplies the parts between the selector and the links.
topBar :: Placement -> UserMetadata.Model -> DashboardNav -> ShowContext -> TopBar -> Lucid.Html ()
topBar placement userMeta activeNav showContext pageParts =
  Lucid.header_
    ( [ Lucid.id_ "dashboard-top-bar",
        class_ $ base [Tokens.bgMain, Tokens.px8, "sticky", "top-0", "z-10", "border-b", Theme.borderMuted, "h-16", "flex", "items-center"]
      ]
        <> [hxSwapOob_ "true" | placement == OutOfBand]
    )
    $ do
      Lucid.div_ [class_ $ base ["flex", "items-center", "justify-between", "w-full"]] $ do
        -- Left side: show selector and the leading part of the page
        Lucid.div_ [class_ $ base ["flex", "items-center", Tokens.gap4]] $ do
          -- Show selector (only for show-scoped pages that have a show)
          sequence_ mSelector
          -- Summary text, filters, or date navigation. The element takes no
          -- space when the page gives nothing. A divider is at its left when
          -- the selector is before it.
          Lucid.div_ [class_ $ base (["flex", "items-center", Tokens.gap3, "empty:hidden"] <> foldMap (const dividerClasses) mSelector)] pageParts.tbLeading
        -- Right side: the trailing part of the page, the notification link,
        -- and the back to site link
        Lucid.div_ [class_ $ base ["flex", "items-center", Tokens.gap4]] $ do
          pageParts.tbTrailing
          when (hasNotifications userMeta) notificationLink
          Lucid.a_
            [ Lucid.href_ [i|/#{rootGetUrl}|],
              class_ $ base [Tokens.textSm, Tokens.fgMuted, "hover:text-[var(--theme-fg)]"]
            ]
            "Back to Site"
  where
    mSelector :: Maybe (Lucid.Html ())
    mSelector = case showContext of
      ForShow currentShow selectorShows
        | isShowScoped activeNav -> Just (showSelector activeNav selectorShows currentShow)
      _ -> Nothing

    dividerClasses :: [Text]
    dividerClasses = ["border-l", Tokens.borderMuted, "pl-4"]

--------------------------------------------------------------------------------
-- Notifications

-- | The notification link of the top bar, in the wrapper that loads its
-- state.
--
-- The wrapper requests the status route when it enters the page, each 60
-- seconds, and after each route that changes a notification. The answer
-- replaces the content of the wrapper and brings the floats out of band. The
-- top bar comes again with each HTMX page, so the wrapper also loads again
-- after each page change.
--
-- The target of the request is the wrapper, not @#main-content@. The script
-- that aborts an older page request and the script that clears the banners
-- thus ignore it. The attribute @data-quiet@ tells the error banner script to
-- show no banner when the request fails.
notificationLink :: Lucid.Html ()
notificationLink =
  Lucid.div_
    [ Lucid.id_ "notification-link",
      hxGet_ [i|/#{dashboardNotificationsStatusUrl}|],
      hxTrigger_ [i|load, every 60s, #{changedEvent} from:body|],
      hxTarget_ "this",
      hxSwap_ "innerHTML",
      LucidBase.makeAttributes "data-quiet" ""
    ]
    (linkContent 0)

-- | The link to the inbox, with a chip that holds the unread count. The chip
-- is absent when the count is 0.
--
-- The link swaps the main content, as a sidebar link does.
linkContent ::
  -- | The number of unread notifications
  Int64 ->
  Lucid.Html ()
linkContent count =
  Lucid.a_
    ( [ Lucid.href_ [i|/#{dashboardNotificationsGetUrl}|],
        class_ $ base ["flex", "items-center", Tokens.gap2, Tokens.textSm, Tokens.fgMuted, "hover:text-[var(--theme-fg)]"]
      ]
        <> mainContentSwap dashboardNotificationsGetUrl
    )
    $ do
      "Notifications"
      when (count > 0) $
        Badge.badge Badge.Compact Badge.Inverse (Lucid.toHtml (show count))

--------------------------------------------------------------------------------

-- | Load dashboard frame (full page)
loadDashboardFrame ::
  (Log.MonadLog m, MonadThrow m) =>
  Maybe GoogleAnalyticsId ->
  UserMetadata.Model ->
  -- | The flash message of the request
  Maybe FlashMessage ->
  ShowContext ->
  DashboardNav ->
  Page ->
  m (Lucid.Html ())
loadDashboardFrame mGoogleAnalyticsId user mFlash showContext nav page =
  pure $ template mGoogleAnalyticsId user mFlash showContext nav page

-- | The response to an HTMX request for a dashboard page.
--
-- HTMX swaps the body of the page into the main element. The document head
-- stays as it is, so the body of a show page brings the cookie script with
-- it. HTMX runs the script after the swap.
--
-- The sidebar navigation and the top bar go out of band. HTMX puts each one
-- in place of its copy in the frame, so the frame describes the new page.
htmxResponse ::
  UserMetadata.Model ->
  ShowContext ->
  DashboardNav ->
  Page ->
  Lucid.Html ()
htmxResponse userMeta showContext activeNav page = do
  currentShowCookieTag showContext
  pageColumn page
  sidebarNav OutOfBand userMeta activeNav showContext
  topBar OutOfBand userMeta activeNav showContext page.pageTopBar
