module API.Dashboard.Notifications.New.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.New.Get.Templates (template)
import Component.Tailwind qualified as Tailwind
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Data.Time (UTCTime (..), fromGregorian)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Notifications.New.Get.Templates" $ do
  it "writes the title, the section titles, and the buttons in ALL CAPS" $ do
    let html = render (template activeShows)
    html `shouldSatisfy` Text.isInfixOf ">NEW MESSAGE<"
    html `shouldSatisfy` Text.isInfixOf "<h2 class=\"fb-section-title\">MESSAGE</h2>"
    html `shouldSatisfy` Text.isInfixOf "<h2 class=\"fb-section-title\">AUDIENCE</h2>"
    html `shouldSatisfy` Text.isInfixOf ">CANCEL<"
    html `shouldSatisfy` Text.isInfixOf ">SEND MESSAGE<"

  it "has the form action, and the fields title and body" $ do
    let html = render (template activeShows)
    html `shouldSatisfy` Text.isInfixOf "data-htmx-action=\"/dashboard/notifications/new\""
    html `shouldSatisfy` Text.isInfixOf "name=\"title\""
    html `shouldSatisfy` Text.isInfixOf "<textarea"
    html `shouldSatisfy` Text.isInfixOf "name=\"body\""

  it "has the three audience choices, with all hosts selected" $ do
    let html = render (template activeShows)
    openingTag "value=\"all_hosts\"" html `shouldSatisfy` maybe False (Text.isInfixOf "checked")
    openingTag "value=\"role\"" html `shouldSatisfy` maybe False (Text.isInfixOf "name=\"audience\"")
    openingTag "value=\"show\"" html `shouldSatisfy` maybe False (Text.isInfixOf "name=\"audience\"")

  it "shows the role select and the show select only for their choice" $ do
    let html = render (template activeShows)
    html `shouldSatisfy` Text.isInfixOf "x-show=\"fields.audience.value === &#39;role&#39;\""
    html `shouldSatisfy` Text.isInfixOf "x-show=\"fields.audience.value === &#39;show&#39;\""
    openingTag "&#39;role&#39;" html `shouldSatisfy` maybe False (Text.isInfixOf "display: none;")

  it "offers the roles Host, Staff, and Admin, and not User" $ do
    let roleSelect = selectNamed "role" (render (template activeShows))
    roleSelect `shouldSatisfy` Text.isInfixOf "<option value=\"Host\">Host</option>"
    roleSelect `shouldSatisfy` Text.isInfixOf "<option value=\"Staff\">Staff</option>"
    roleSelect `shouldSatisfy` Text.isInfixOf "<option value=\"Admin\">Admin</option>"
    roleSelect `shouldNotSatisfy` Text.isInfixOf "value=\"User\""

  it "offers each active show" $ do
    let showSelect = selectNamed "show_id" (render (template activeShows))
    showSelect `shouldSatisfy` Text.isInfixOf "<option value=\"3\">Night Drive</option>"
    showSelect `shouldSatisfy` Text.isInfixOf "<option value=\"5\">Sunrise &amp; Coffee</option>"

  it "uses only classes that are in the Tailwind safelist, or form builder classes" $ do
    let html = render (template activeShows)
    filter (\c -> c `notElem` Tailwind.safelist && not ("fb-" `Text.isPrefixOf` c)) (classesOf html)
      `shouldBe` []

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Text
render = Lazy.toStrict . Lucid.renderText

-- | Every class in the @class@ attributes of the HTML.
classesOf :: Text -> [Text]
classesOf html =
  nub $ foldMap (Text.words . Text.takeWhile (/= '"')) (drop 1 (Text.splitOn " class=\"" html))

-- | The opening tag of the first element whose opening tag holds the needle.
openingTag :: Text -> Text -> Maybe Text
openingTag needle html =
  case filter (Text.isInfixOf needle) tags of
    tag : _ -> Just tag
    [] -> Nothing
  where
    tags = ("<" <>) . Text.takeWhile (/= '>') <$> drop 1 (Text.splitOn "<" html)

-- | The select element with the name, from its opening tag to its end tag.
selectNamed :: Text -> Text -> Text
selectNamed name html =
  fst . Text.breakOn "</select>" . snd $ Text.breakOn ("name=\"" <> name <> "\"") html

activeShows :: [Shows.Model]
activeShows = [activeShow 3 "Night Drive" "night-drive", activeShow 5 "Sunrise & Coffee" "sunrise-coffee"]

activeShow :: Shows.Id -> Text -> Text -> Shows.Model
activeShow showId title slug =
  Shows.Show showId title (Slug slug) Nothing Nothing Shows.Active createdAt createdAt Nothing
  where
    createdAt = UTCTime (fromGregorian 2026 7 1) 0
