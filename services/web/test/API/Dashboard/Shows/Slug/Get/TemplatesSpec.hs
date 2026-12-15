-- | Render tests for the show detail page of the dashboard.
module API.Dashboard.Shows.Slug.Get.TemplatesSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Shows.Slug.Get.Templates.Episode (renderEpisodeCard, renderLatestEpisode)
import API.Dashboard.Shows.Slug.Get.Templates.Page (template)
import API.Dashboard.Shows.Slug.Get.Templates.ShowHeader (renderShowHeader)
import API.Links (dashboardShowEpisodesLinks, rootLink)
import API.Types (DashboardShowEpisodesRoutes (..))
import Component.Badge qualified as Badge
import Component.Card qualified as Card
import Component.InlineAudioPlayer (renderInlineAudioPlayer)
import Data.Text.Lazy qualified as Lazy
import Domain.Types.StorageBackend (StorageBackend (..), defaultLocalConfig)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowTags qualified as ShowTags
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Test.Hspec
import Test.Samples (sampleEpisode, sampleShow, sampleTime)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Shows.Slug.Get.Templates" $ do
  describe "the show header" $ do
    it "is a detail card" $
      render (renderShowHeader backend sampleShow [] [] [])
        `shouldSatisfy` Lazy.isPrefixOf (Lazy.dropEnd 2 (openingTag (Card.section Card.Detail [] mempty)))

    it "shows each tag as a badge, with no link out of the dashboard" $ do
      let html = render (renderShowHeader backend sampleShow [] [] [sampleTag])
      html `shouldSatisfy` Lazy.isInfixOf (render (Badge.badge Badge.Compact Badge.Neutral "jazz"))
      html `shouldNotSatisfy` Lazy.isInfixOf "<a "

    it "has no placeholder text for a show with no logo" $ do
      let html = render (renderShowHeader backend sampleShow [] [] [])
      html `shouldNotSatisfy` Lazy.isInfixOf "[SHOW IMAGE]"
      html `shouldSatisfy` Lazy.isInfixOf "No logo"

  describe "an episode" $ do
    let withAudio = sampleEpisode {Episodes.audioFilePath = Just "audio/episodes/sample.mp3"}

    it "links to the episode page of the dashboard" $ do
      let detailUrl = Lazy.fromStrict (rootLink (dashboardShowEpisodesLinks.detail (Shows.slug sampleShow) (Episodes.EpisodeNumber 1)))
      render (renderLatestEpisode backend sampleShow sampleEpisode []) `shouldSatisfy` Lazy.isInfixOf detailUrl
      render (renderEpisodeCard backend sampleShow sampleEpisode) `shouldSatisfy` Lazy.isInfixOf detailUrl

    it "names the episode in its title" $ do
      render (renderLatestEpisode backend sampleShow sampleEpisode []) `shouldSatisfy` Lazy.isInfixOf "Episode 1"
      render (renderEpisodeCard backend sampleShow sampleEpisode) `shouldSatisfy` Lazy.isInfixOf "Episode 1"

    it "has no placeholder text for an episode with no artwork" $ do
      render (renderLatestEpisode backend sampleShow sampleEpisode []) `shouldNotSatisfy` Lazy.isInfixOf "[EP IMG]"
      render (renderEpisodeCard backend sampleShow sampleEpisode) `shouldNotSatisfy` Lazy.isInfixOf "[EP IMG]"

    it "plays the latest episode with the audio player of the episode detail page" $ do
      let latest = render (renderLatestEpisode backend sampleShow withAudio [])
      latest `shouldSatisfy` Lazy.isInfixOf "dashboard-show-episode-1"
      -- The old page had a "Now Playing" line in its own copy of the player.
      latest `shouldNotSatisfy` Lazy.isInfixOf "Now Playing"

    it "plays an earlier episode with the small play button of the tables" $ do
      let card = render (renderEpisodeCard backend sampleShow withAudio)
      card `shouldSatisfy` Lazy.isInfixOf "audio/episodes/sample.mp3"
      card `shouldSatisfy` Lazy.isInfixOf (Lazy.takeWhile (/= '>') (render (renderInlineAudioPlayer "x")))

  describe "the page" $ do
    it "shows a show with no episodes the empty state card, with dashboard words" $ do
      let html = render (template backend sampleShow [] [] [] [] [] 1)
      html `shouldSatisfy` Lazy.isInfixOf (openingTag (Card.card Card.EmptyState [] mempty))
      html `shouldNotSatisfy` Lazy.isInfixOf "Check back soon"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | The opening tag of the first element.
openingTag :: Lucid.Html () -> Lazy.Text
openingTag html = Lazy.takeWhile (/= '>') (render html) <> ">"

backend :: StorageBackend
backend = LocalStorage defaultLocalConfig

sampleTag :: ShowTags.Model
sampleTag =
  ShowTags.ShowTag
    { ShowTags.stId = ShowTags.Id 1,
      ShowTags.stName = "jazz",
      ShowTags.stCreatedAt = sampleTime
    }
