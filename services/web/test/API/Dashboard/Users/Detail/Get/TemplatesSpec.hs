-- | Render tests for the parts of the user detail page.
module API.Dashboard.Users.Detail.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Users.Detail.Get.Templates.Page (renderEpisodeCard, renderFields, renderSection, renderShowCard)
import API.Dashboard.Users.Get.Templates.Page (renderRoleBadge)
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleEpisode, sampleShow, sampleTime, sampleUserMetadata)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Users.Detail.Get.Templates" $ do
  it "renders a section as a detail card with its title" $ do
    let html = render (renderSection "SHOWS" "x")
    html `shouldSatisfy` Lazy.isPrefixOf (openingTagOf (Card.section Card.Detail ["mb-6"] mempty))
    html `shouldSatisfy` Lazy.isInfixOf "SHOWS"

  it "shows the role as the badge of the users list" $
    render (renderFields sampleUserMetadata)
      `shouldSatisfy` Lazy.isInfixOf (render (renderRoleBadge UserMetadata.Host))

  it "puts the fields in a description list" $
    render (renderFields sampleUserMetadata) `shouldSatisfy` Lazy.isPrefixOf "<dl"

  it "renders a show as an inset card" $
    render (renderShowCard sampleShow)
      `shouldSatisfy` Lazy.isPrefixOf (openingTagOf (Card.card Card.Inset [] mempty))

  it "renders an episode as an inset card" $
    render (renderEpisodeCard sampleEpisode)
      `shouldSatisfy` Lazy.isPrefixOf (openingTagOf (Card.card Card.Inset [] mempty))

  it "shows the archived status of an episode as a badge" $ do
    let archived = sampleEpisode {Episodes.deletedAt = Just sampleTime}
    render (renderEpisodeCard archived)
      `shouldSatisfy` Lazy.isInfixOf (render (Badge.badge Badge.Compact Badge.Neutral "Archived"))
    render (renderEpisodeCard sampleEpisode) `shouldNotSatisfy` Lazy.isInfixOf "Archived"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | The opening tag of the first element.
openingTagOf :: Lucid.Html () -> Lazy.Text
openingTagOf html = Lazy.takeWhile (/= '>') (render html) <> ">"
