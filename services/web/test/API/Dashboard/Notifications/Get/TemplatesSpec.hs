module API.Dashboard.Notifications.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.Notifications.Get.Templates.Page (renderRow, summary, template)
import App.Dashboard.Page (Page (..), TopBar (..))
import Component.Table (rowAttrs)
import Component.Tailwind qualified as Tailwind
import Data.List (nub)
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Effects.Notifications (Item (..), Notification (..), StaffMessageData (..))
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Notifications.Get.Templates" $ do
  it "an unread row has the square marker, a bold title, and a Mark Read button" $ do
    let html = render (renderRow (item Nothing))
    html `shouldSatisfy` Lazy.isInfixOf "aria-label=\"Unread\""
    openingTag "href=\"/dashboard/notifications/7\"" html `shouldSatisfy` maybe False (Lazy.isInfixOf "font-bold")
    html `shouldSatisfy` Lazy.isInfixOf "Mark Read"
    html `shouldSatisfy` Lazy.isInfixOf "hx-post=\"/dashboard/notifications/7/read\""
    html `shouldSatisfy` Lazy.isInfixOf "hx-target=\"closest tr\""
    html `shouldSatisfy` Lazy.isInfixOf "hx-swap=\"outerHTML\""

  it "a read row has no marker and no Mark Read button" $ do
    let html = render (renderRow (item (Just createdAt)))
    html `shouldNotSatisfy` Lazy.isInfixOf "aria-label=\"Unread\""
    html `shouldNotSatisfy` Lazy.isInfixOf "Mark Read"
    openingTag "href=\"/dashboard/notifications/7\"" html `shouldSatisfy` maybe False (not . Lazy.isInfixOf "font-bold")

  it "a row shows the title, the body cut to 2 lines, the source, and the time in Pacific time" $ do
    let html = render (renderRow (item Nothing))
    html `shouldSatisfy` Lazy.isInfixOf "Studio closed"
    openingTag "line-clamp-2" html `shouldSatisfy` maybe False (Lazy.isInfixOf "<p")
    html `shouldSatisfy` Lazy.isInfixOf "The studio is closed on Friday."
    html `shouldSatisfy` Lazy.isInfixOf "Station staff"
    html `shouldSatisfy` Lazy.isInfixOf "Jun 30, 2026 8:30 PM"

  it "a row links to the open route with a plain link" $ do
    let html = render (renderRow (item Nothing))
    openingTag "href=\"/dashboard/notifications/7\"" html `shouldSatisfy` maybe False (Lazy.isPrefixOf "<a ")
    openingTag "href=\"/dashboard/notifications/7\"" html `shouldSatisfy` maybe False (not . Lazy.isInfixOf "hx-")
    html `shouldNotSatisfy` Lazy.isInfixOf "hx-get"

  it "escapes a message title and body" $ do
    let html = render (renderRow (messageItem "<b>x</b>" "<b>y</b>" Nothing))
    html `shouldSatisfy` Lazy.isInfixOf "&lt;b&gt;x&lt;/b&gt;"
    html `shouldSatisfy` Lazy.isInfixOf "&lt;b&gt;y&lt;/b&gt;"
    html `shouldNotSatisfy` Lazy.isInfixOf "<b>"

  it "the summary says '3 unread • 6 total'" $ do
    let html = render (summary (Notifications.Counts 3 0 6))
    html `shouldSatisfy` Lazy.isInfixOf "id=\"notifications-summary\""
    textContent html `shouldBe` "3 unread•6 total"

  it "the top bar has the Unread only checkbox, Mark All Read, and no New Message button for a Host" $ do
    let page = template Host (Notifications.Counts 1 1 1) False [item Nothing] Nothing
        leading = render page.pageTopBar.tbLeading
        trailing = render page.pageTopBar.tbTrailing
    leading `shouldSatisfy` Lazy.isInfixOf "name=\"unread\""
    leading `shouldSatisfy` Lazy.isInfixOf "Unread only"
    leading `shouldSatisfy` Lazy.isInfixOf "id=\"notifications-summary\""
    trailing `shouldSatisfy` Lazy.isInfixOf "Mark All Read"
    trailing `shouldSatisfy` Lazy.isInfixOf "hx-post=\"/dashboard/notifications/read-all\""
    trailing `shouldSatisfy` Lazy.isInfixOf "hx-target=\"#main-content\""
    trailing `shouldNotSatisfy` Lazy.isInfixOf "New Message"

  it "the top bar has the New Message button for Staff" $ do
    let trailing = render (template Staff (Notifications.Counts 1 1 1) False [item Nothing] Nothing).pageTopBar.tbTrailing
    openingTag "href=\"/dashboard/notifications/new\"" trailing `shouldSatisfy` maybe False (Lazy.isPrefixOf "<a ")
    trailing `shouldSatisfy` Lazy.isInfixOf "New Message"
    trailing `shouldSatisfy` Lazy.isInfixOf "Mark All Read"

  it "the top bar has the New Message button for Admin" $ do
    let trailing = render (template Admin (Notifications.Counts 1 1 1) False [item Nothing] Nothing).pageTopBar.tbTrailing
    trailing `shouldSatisfy` Lazy.isInfixOf "href=\"/dashboard/notifications/new\""

  -- The table and the row element come from "Component.Table", so the test
  -- leaves out their classes.
  it "the rows, the top bar, and the empty state use only classes in the Tailwind safelist" $ do
    let emptyPage = template Staff (Notifications.Counts 0 0 0) False [] Nothing
        html =
          render (renderRow (item Nothing))
            <> render (renderRow (item (Just createdAt)))
            <> render emptyPage.pageTopBar.tbLeading
            <> render emptyPage.pageTopBar.tbTrailing
            <> render emptyPage.pageBody
        tableClasses = classesOf (render (Lucid.tr_ (rowAttrs "row") mempty))
        pageClasses = filter (`notElem` tableClasses) (classesOf html)
    filter ((`notElem` Tailwind.safelist) . Lazy.toStrict) pageClasses `shouldBe` []

  it "the sentinel of the page loads the rows before the cursor, with the unread flag" $ do
    let body = render (template Host (Notifications.Counts 1 1 1) True [item Nothing] (Just (Notifications.Id 7))).pageBody
    openingTag "id=\"load-more-sentinel\"" body
      `shouldSatisfy` maybe False (Lazy.isInfixOf "hx-get=\"/dashboard/notifications?unread&amp;before=7\"")

  it "the sentinel of the rows fragment loads the rows before the cursor, with the unread flag" $ do
    let html = render (renderItemsFragment True [item Nothing] (Just (Notifications.Id 7)))
    openingTag "id=\"load-more-sentinel\"" html
      `shouldSatisfy` maybe False (Lazy.isInfixOf "hx-get=\"/dashboard/notifications?unread&amp;before=7\"")

  it "has no sentinel when no other page exists" $ do
    let body = render (template Host (Notifications.Counts 1 1 1) False [item Nothing] Nothing).pageBody
    body `shouldNotSatisfy` Lazy.isInfixOf "load-more-sentinel"

  it "shows an empty state when there are no rows" $ do
    let page = template Host (Notifications.Counts 0 0 0) False [] Nothing
        body = render page.pageBody
    body `shouldSatisfy` Lazy.isInfixOf "No notifications."
    body `shouldNotSatisfy` Lazy.isInfixOf "notifications-table-body"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | The opening tag of the first element whose opening tag holds the needle.
openingTag :: Lazy.Text -> Lazy.Text -> Maybe Lazy.Text
openingTag needle html =
  case filter (Lazy.isInfixOf needle) tags of
    tag : _ -> Just tag
    [] -> Nothing
  where
    tags = ("<" <>) . Lazy.takeWhile (/= '>') <$> drop 1 (Lazy.splitOn "<" html)

-- | Every class in the @class@ attributes of the HTML.
classesOf :: Lazy.Text -> [Lazy.Text]
classesOf html =
  nub $ foldMap (Lazy.words . Lazy.takeWhile (/= '"')) (drop 1 (Lazy.splitOn " class=\"" html))

-- | The text of the HTML, with the tags taken out.
textContent :: Lazy.Text -> Lazy.Text
textContent html = Lazy.concat (Lazy.drop 1 . Lazy.dropWhile (/= '>') <$> Lazy.splitOn "<" html)

-- | 2026-07-01 03:30 UTC, which is 2026-06-30 20:30 in Pacific time.
createdAt :: UTCTime
createdAt = UTCTime (fromGregorian 2026 7 1) (3 * 3600 + 1800)

item :: Maybe UTCTime -> Item
item = messageItem "Studio closed" "The studio is closed on Friday."

messageItem :: Lazy.Text -> Lazy.Text -> Maybe UTCTime -> Item
messageItem title body readAt =
  Item
    { itemId = Notifications.Id 7,
      itemNotification =
        StaffMessage
          StaffMessageData
            { smdTitle = Lazy.toStrict title,
              smdBody = Lazy.toStrict body,
              smdSenderName = "Station Manager"
            },
      itemCreatedAt = createdAt,
      itemReadAt = readAt
    }
