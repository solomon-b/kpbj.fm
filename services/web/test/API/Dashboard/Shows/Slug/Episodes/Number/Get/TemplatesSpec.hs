-- | Render tests for the episode detail page of the dashboard.
module API.Dashboard.Shows.Slug.Episodes.Number.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Episodes.Number.Get.Templates.Page (template)
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Domain.Types.StorageBackend (StorageBackend (..), defaultLocalConfig)
import Effects.Database.Tables.EpisodeTags qualified as EpisodeTags
import Effects.Database.Tables.EpisodeTrack qualified as EpisodeTrack
import Effects.Database.Tables.Episodes qualified as Episodes
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleEpisode, sampleShow, sampleTime, sampleUserMetadata)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Shows.Slug.Episodes.Number.Get.Templates" $ do
  it "renders one detail card for an episode with no audio and no tracks" $
    Lazy.count detailCardTag (page sampleEpisode [] []) `shouldBe` 1

  it "renders a detail card for the details, the audio, and the tracks" $ do
    let episode = sampleEpisode {Episodes.audioFilePath = Just "audio/episodes/sample.mp3"}
    Lazy.count detailCardTag (page episode [sampleTrack] []) `shouldBe` 3

  it "names the episode in the title" $
    page sampleEpisode [] [] `shouldSatisfy` Lazy.isInfixOf ">Episode 1</h2>"

  it "says that an episode has no artwork, with no placeholder text" $ do
    let html = page sampleEpisode [] []
    html `shouldSatisfy` Lazy.isInfixOf "No artwork"
    html `shouldNotSatisfy` Lazy.isInfixOf "[EPISODE ARTWORK]"

  it "shows each tag as a badge" $
    page sampleEpisode [] [sampleTag]
      `shouldSatisfy` Lazy.isInfixOf (render (Badge.badge Badge.Compact Badge.Neutral "#jazz"))

  it "shows the archived status with the badge of the episodes list" $ do
    let archived = sampleEpisode {Episodes.deletedAt = Just sampleTime}
    page archived [] []
      `shouldSatisfy` Lazy.isInfixOf (render (Badge.badge Badge.Compact Badge.Error "ARCHIVED"))

  it "lists each track with its number, title, and artist" $ do
    let html = page sampleEpisode [sampleTrack] []
    html `shouldSatisfy` Lazy.isInfixOf "1."
    html `shouldSatisfy` Lazy.isInfixOf "So What"
    html `shouldSatisfy` Lazy.isInfixOf "Miles Davis"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | The page for the episode, its tracks, and its tags.
page :: Episodes.Model -> [EpisodeTrack.Model] -> [EpisodeTags.Model] -> Lazy.Text
page episode tracks tags =
  render (template (LocalStorage defaultLocalConfig) sampleUserMetadata sampleShow episode tracks tags)

-- | The start of the opening tag of a detail card, up to the classes that
-- the caller adds.
detailCardTag :: Lazy.Text
detailCardTag = Lazy.dropEnd 1 (Lazy.takeWhile (/= '>') (render (Card.card Card.Detail [] mempty)))

sampleTag :: EpisodeTags.Model
sampleTag =
  EpisodeTags.EpisodeTag
    { EpisodeTags.etId = EpisodeTags.Id 1,
      EpisodeTags.etName = "jazz",
      EpisodeTags.etCreatedAt = sampleTime
    }

sampleTrack :: EpisodeTrack.Model
sampleTrack =
  EpisodeTrack.EpisodeTrack
    { EpisodeTrack.id = EpisodeTrack.Id 1,
      EpisodeTrack.episodeId = Episodes.Id 1,
      EpisodeTrack.trackNumber = 1,
      EpisodeTrack.title = "So What",
      EpisodeTrack.artist = "Miles Davis",
      EpisodeTrack.createdAt = sampleTime
    }
