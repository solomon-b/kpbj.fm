module API.Dashboard.Notifications.Status.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Status.Get.Handler (Status (..))
import API.Dashboard.Notifications.Status.Get.Templates (linkContent, template)
import Component.Tailwind qualified as Tailwind
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Notifications (Item (..), Notification (..), StaffMessageData (..))
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Notifications.Status.Get.Templates" $ do
  it "the link has no chip for a count of 0" $ do
    let html = render (linkContent 0)
    html `shouldSatisfy` Text.isInfixOf "Notifications"
    html `shouldNotSatisfy` Text.isInfixOf "<span"

  it "the link has a chip with the count" $ do
    let html = render (linkContent 3)
    html `shouldSatisfy` Text.isInfixOf ">3<"
    html `shouldSatisfy` Text.isInfixOf "<span"

  it "the link opens the inbox with the main content swap" $ do
    let html = render (linkContent 0)
    html `shouldSatisfy` Text.isInfixOf "href=\"/dashboard/notifications\""
    html `shouldSatisfy` Text.isInfixOf "hx-get=\"/dashboard/notifications\""
    html `shouldSatisfy` Text.isInfixOf "hx-target=\"#main-content\""
    html `shouldSatisfy` Text.isInfixOf "hx-push-url=\"true\""

  it "the floats go out of band into the floats element, as a full replacement" $ do
    let html = render (template (Status 2 [] 0))
    html `shouldSatisfy` Text.isInfixOf "<div id=\"notification-floats\" hx-swap-oob=\"innerHTML\">"
    -- The link comes first, so HTMX puts it in the wrapper.
    fst (Text.breakOn "notification-floats" html) `shouldSatisfy` Text.isInfixOf ">2<"

  it "has no element that loads on its own" $
    render (template (Status 2 [item 7, item 8] 4)) `shouldNotSatisfy` Text.isInfixOf "hx-trigger"

  it "renders one float for each item, with the open URL and the close URL of that item" $ do
    let html = render (template (Status 2 [item 7, item 8] 0))
    Text.count "data-float=\"\"" html `shouldBe` 2
    html `shouldSatisfy` Text.isInfixOf "href=\"/dashboard/notifications/7\""
    html `shouldSatisfy` Text.isInfixOf "hx-post=\"/dashboard/notifications/7/close\""
    html `shouldSatisfy` Text.isInfixOf "href=\"/dashboard/notifications/8\""
    html `shouldSatisfy` Text.isInfixOf "hx-post=\"/dashboard/notifications/8/close\""
    html `shouldSatisfy` Text.isInfixOf "Studio closed"

  it "adds the more line only when sMore is above 0" $ do
    render (template (Status 5 [item 7] 2)) `shouldSatisfy` Text.isInfixOf "2 more notifications"
    render (template (Status 5 [item 7] 0)) `shouldNotSatisfy` Text.isInfixOf "more notification"

  it "uses only classes that are in the Tailwind safelist" $ do
    let html = render (template (Status 3 [item 7] 2))
    filter (`notElem` Tailwind.safelist) (classesOf html) `shouldBe` []

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Text
render = Lazy.toStrict . Lucid.renderText

-- | Every class in the @class@ attributes of the HTML.
classesOf :: Text -> [Text]
classesOf html =
  nub $ foldMap (Text.words . Text.takeWhile (/= '"')) (drop 1 (Text.splitOn " class=\"" html))

item :: Int -> Item
item n =
  Item
    { itemId = Notifications.Id (fromIntegral n),
      itemNotification =
        StaffMessage
          StaffMessageData
            { smdTitle = "Studio closed",
              smdBody = "The studio is closed on Friday.",
              smdSenderName = "Station Manager"
            },
      itemCreatedAt = UTCTime (fromGregorian 2026 7 1) 0,
      itemReadAt = Nothing
    }
