module API.Dashboard.Notifications.Id.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Id.Get.Templates (template)
import App.Dashboard.Page (Page (..), TopBar (..), Width (..))
import Data.Text (Text)
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Notifications (Item (..), Notification (..), StaffMessageData (..))
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Notifications.Id.Get.Templates" $ do
  it "shows the title, the sender, the time, and the body in one Card.Detail" $ do
    let page = template (message "Studio closed" "The studio is closed on Friday.")
        body = render page.pageBody
    page.pageWidth `shouldBe` Narrow
    body `shouldSatisfy` Lazy.isInfixOf "Studio closed"
    body `shouldSatisfy` Lazy.isInfixOf "Station Manager"
    body `shouldSatisfy` Lazy.isInfixOf "Jun 30, 2026 8:30 PM"
    body `shouldSatisfy` Lazy.isInfixOf "The studio is closed on Friday."
    -- The padding class of Card.Detail. One card has it once.
    Lazy.count "p-6" body `shouldBe` 1

  it "keeps the line breaks of the body" $ do
    let body = render (template (message "Hours" "Line one\nLine two")).pageBody
    body `shouldSatisfy` Lazy.isInfixOf "whitespace-pre-wrap"
    body `shouldSatisfy` Lazy.isInfixOf "Line one\nLine two"

  it "escapes the body" $ do
    let body = render (template (message "Hours" "<script>x</script>")).pageBody
    body `shouldSatisfy` Lazy.isInfixOf "&lt;script&gt;x&lt;/script&gt;"
    body `shouldNotSatisfy` Lazy.isInfixOf "<script>"

  it "has an All Notifications button in the top bar" $ do
    let trailing = render (template (message "Hours" "Open")).pageTopBar.tbTrailing
    trailing `shouldSatisfy` Lazy.isInfixOf "All Notifications"
    trailing `shouldSatisfy` Lazy.isInfixOf "href=\"/dashboard/notifications\""

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | A staff message, sent 2026-07-01 03:30 UTC (2026-06-30 20:30 Pacific).
message :: Text -> Text -> Item
message title body =
  Item
    { itemId = Notifications.Id 7,
      itemNotification =
        StaffMessage
          StaffMessageData
            { smdTitle = title,
              smdBody = body,
              smdSenderName = "Station Manager"
            },
      itemCreatedAt = UTCTime (fromGregorian 2026 7 1) (3 * 3600 + 1800),
      itemReadAt = Just (UTCTime (fromGregorian 2026 7 1) (4 * 3600))
    }
