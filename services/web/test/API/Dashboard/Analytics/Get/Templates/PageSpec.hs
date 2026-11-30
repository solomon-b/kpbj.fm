module API.Dashboard.Analytics.Get.Templates.PageSpec (spec) where

--------------------------------------------------------------------------------

import API.Dashboard.Analytics.Get.Templates.Page (template)
import API.Dashboard.Analytics.Get.Types
import App.Dashboard.Page (Page (..), TopBar (..))
import Component.Card qualified as Card
import Data.Text.Lazy qualified as Lazy
import Design.Tokens qualified as Tokens
import Lucid qualified
import Test.Hspec

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "API.Dashboard.Analytics.Get.Templates.Page" $ do
  let page = template Range30d (Just 5) fixture
      bar = renderTopBar page
      body = Lucid.renderText (pageBody page)
      html = bar <> body

  it "puts the live count, the ranges, and the refresh button in the top bar" $ do
    bar `shouldSatisfy` Lazy.isInfixOf "Live listeners: 5"
    bar `shouldSatisfy` Lazy.isInfixOf "href=\"/dashboard/analytics?range=24h\""
    bar `shouldSatisfy` Lazy.isInfixOf ">Refresh<"
    body `shouldNotSatisfy` Lazy.isInfixOf "/dashboard/analytics?range="

  it "says when the live count is not available" $
    renderTopBar (template Range30d Nothing fixture)
      `shouldSatisfy` Lazy.isInfixOf "Live listeners: not available"

  it "puts each of the nine panels in a detail card" $
    Lazy.count (openingTag (Card.card Card.Detail [] mempty)) body `shouldBe` 9

  it "has an inline style only on the heatmap grid and on a cell with data" $
    Lazy.count "style=" body `shouldBe` 2

  it "links each range to the page with hx-get into #main-content" $ do
    html `shouldSatisfy` Lazy.isInfixOf "href=\"/dashboard/analytics?range=24h\""
    html `shouldSatisfy` Lazy.isInfixOf "hx-get=\"/dashboard/analytics?range=90d\""
    html `shouldSatisfy` Lazy.isInfixOf "href=\"/dashboard/analytics?range=all\""
    html `shouldSatisfy` Lazy.isInfixOf "hx-target=\"#main-content\""
    html `shouldSatisfy` Lazy.isInfixOf "hx-push-url=\"true\""

  it "starts the new page at the top of the window from each range link" $
    anchorsTo "/dashboard/analytics?range=30d" html
      `shouldSatisfy` all (Lazy.isInfixOf "hx-swap=\"innerHTML show:window:top\"")

  it "marks only the current range as active" $ do
    anchorsTo "/dashboard/analytics?range=30d" html `shouldSatisfy` any (Lazy.isInfixOf activeClass)
    anchorsTo "/dashboard/analytics?range=7d" html `shouldNotSatisfy` any (Lazy.isInfixOf activeClass)

  it "pushes the URL only from the links to another range" $ do
    let currentLinks = anchorsTo "/dashboard/analytics?range=30d" html
    length currentLinks `shouldBe` 2
    currentLinks `shouldNotSatisfy` any (Lazy.isInfixOf "hx-push-url")
    anchorsTo "/dashboard/analytics?range=7d" html `shouldSatisfy` all (Lazy.isInfixOf "hx-push-url=\"true\"")

  it "renders the stats as text" $ do
    html `shouldSatisfy` Lazy.isInfixOf ">7<"
    html `shouldSatisfy` Lazy.isInfixOf ">3.8<"
    html `shouldSatisfy` Lazy.isInfixOf ">12<"

  it "renders top episodes as links" $
    html `shouldSatisfy` Lazy.isInfixOf "href=\"/shows/jazz-hour/episodes/5\""

  it "escapes a GA label" $ do
    html `shouldSatisfy` Lazy.isInfixOf "&lt;script&gt;alert(1)&lt;/script&gt;"
    html `shouldNotSatisfy` Lazy.isInfixOf "<script>alert(1)"

  it "puts the chart series in data-chart" $
    html
      `shouldSatisfy` Lazy.isInfixOf
        "data-chart=\"{&quot;labels&quot;:[&quot;2026-11-20T00:00:00Z&quot;,&quot;2026-11-20T01:00:00Z&quot;],&quot;values&quot;:[3,4.5]}\""

  it "has the three new panels" $ do
    html `shouldSatisfy` Lazy.isInfixOf "Listeners by Hour (PT)"
    html `shouldSatisfy` Lazy.isInfixOf "Newsletter"
    html `shouldSatisfy` Lazy.isInfixOf "Top Shows"

  it "labels the heatmap rows and gives a cell its value" $ do
    html `shouldSatisfy` Lazy.isInfixOf ">Mon<"
    html `shouldSatisfy` Lazy.isInfixOf ">Sun<"
    html `shouldSatisfy` Lazy.isInfixOf "title=\"Mon 19:00 \183 5.0\""

  it "renders the newsletter chart and numbers" $ do
    html
      `shouldSatisfy` Lazy.isInfixOf
        "data-chart=\"{&quot;labels&quot;:[&quot;2026-06-10&quot;,&quot;2026-06-12&quot;],&quot;values&quot;:[12,13]}\""
    html `shouldSatisfy` Lazy.isInfixOf ">13<"
    html `shouldSatisfy` Lazy.isInfixOf ">3<"

  it "escapes a show title and links to the show" $ do
    html `shouldSatisfy` Lazy.isInfixOf "&lt;b&gt;Show&lt;/b&gt;"
    html `shouldNotSatisfy` Lazy.isInfixOf "<b>Show</b>"
    html `shouldSatisfy` Lazy.isInfixOf "href=\"/shows/bold-show\""

  it "renders empty states for the new panels" $ do
    let empty = Lucid.renderText (pageBody (template Range7d Nothing emptyData))
    empty `shouldNotSatisfy` Lazy.isInfixOf "title=\"Mon"
    Lazy.count "No episode plays in this period." empty `shouldBe` 2
    Lazy.count "No data in this period." empty `shouldBe` 5

  it "renders empty states for a range with no data" $ do
    let empty = Lucid.renderText (pageBody (template Range7d Nothing emptyData))
    empty `shouldSatisfy` Lazy.isInfixOf "No episode plays in this period."
    empty `shouldSatisfy` Lazy.isInfixOf "No data in this period."
    empty `shouldSatisfy` Lazy.isInfixOf "{&quot;labels&quot;:[],&quot;values&quot;:[]}"

--------------------------------------------------------------------------------

-- | A class that only the active range button has. It is the background of
-- a primary button.
activeClass :: Lazy.Text
activeClass = Lazy.fromStrict Tokens.bgInverse

-- | Both sides of the top bar of a page.
renderTopBar :: Page -> Lazy.Text
renderTopBar p = Lucid.renderText (tbLeading (pageTopBar p) <> tbTrailing (pageTopBar p))

-- | The opening tag of the first element.
openingTag :: Lucid.Html () -> Lazy.Text
openingTag el = Lazy.takeWhile (/= '>') (Lucid.renderText el) <> ">"

-- | The opening tags of every @<a>@ element with the given @href@.
anchorsTo :: Lazy.Text -> Lazy.Text -> [Lazy.Text]
anchorsTo href =
  filter (Lazy.isInfixOf ("href=\"" <> href <> "\""))
    . map (Lazy.takeWhile (/= '>'))
    . drop 1
    . Lazy.splitOn "<a "

fixture :: AnalyticsData
fixture =
  AnalyticsData
    { listeners =
        ListenerData
          { series = ChartSeries ["2026-11-20T00:00:00Z", "2026-11-20T01:00:00Z"] [3, 4.5],
            peak = 7,
            avg = 3.8
          },
      archivePlays = ArchivePlayData {series = ChartSeries ["2026-11-20"] [12], total = 12},
      topEpisodes =
        [TopEpisode {rank = 1, title = "Jazz Hour #5", showTitle = "Jazz Hour", plays = 9, url = "/shows/jazz-hour/episodes/5"}],
      topReferrers = [TopDimensionEntry {rank = 1, label = "<script>alert(1)</script>", sessions = 40}],
      topCountries = [],
      topCities = [],
      listenerHeatmap = Heatmap [[if d == 0 && h == 19 then Just 5 else Nothing | h <- [0 .. 23 :: Int]] | d <- [0 .. 6 :: Int]],
      topShows = [TopShowEntry {rank = 1, title = "<b>Show</b>", plays = 30, url = "/shows/bold-show"}],
      newsletter = NewsletterData {series = ChartSeries ["2026-06-10", "2026-06-12"] [12, 13], total = 13, new = 3}
    }

emptyData :: AnalyticsData
emptyData =
  AnalyticsData
    { listeners = ListenerData {series = ChartSeries [] [], peak = 0, avg = 0},
      archivePlays = ArchivePlayData {series = ChartSeries [] [], total = 0},
      topEpisodes = [],
      topReferrers = [],
      topCountries = [],
      topCities = [],
      listenerHeatmap = Heatmap (replicate 7 (replicate 24 Nothing)),
      topShows = [],
      newsletter = NewsletterData {series = ChartSeries [] [], total = 0, new = 0}
    }
