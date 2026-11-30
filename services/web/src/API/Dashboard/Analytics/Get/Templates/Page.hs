{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module API.Dashboard.Analytics.Get.Templates.Page (template) where

--------------------------------------------------------------------------------

import API.Dashboard.Analytics.Get.Types
import API.Links (dashboardAnalyticsLinks, rootLink, staticAssetLink)
import API.Types (DashboardAnalyticsRoutes (..))
import App.Dashboard.Page qualified as Dashboard
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.DashboardFrame (mainContentLoad, mainContentSwap)
import Component.TopBar qualified as TopBar
import Control.Monad (forM_, when)
import Data.Aeson.Text qualified as Aeson
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as Lazy
import Design (base, class_, desktop, tablet)
import Design.Tokens qualified as Tokens
import Lucid qualified
import Lucid.Alpine
import Servant (toUrlPiece)
import Servant.Links qualified as Links
import Text.Printf (printf)

--------------------------------------------------------------------------------

-- | Analytics dashboard page template.
template ::
  -- | The current range
  AnalyticsRange ->
  -- | The live listener count from Icecast
  Maybe Int64 ->
  -- | The analytics data for the current range
  AnalyticsData ->
  Dashboard.Page
template range mCurrentListeners analytics =
  Dashboard.page (Dashboard.TopBar liveCount rangeControls) $ do
    -- Alpine component wrapper
    -- Chart.js is loaded dynamically in init() to work with HTMX navigation
    Lucid.div_
      [ xData_ "analyticsDashboard()"
      ]
      $ do
        -- Error message
        Lucid.template_ [xIf_ "error"] $
          Lucid.p_ [class_ $ base [Tokens.textSm, Tokens.errorText, Tokens.mb4], xText_ "error"] mempty

        -- Charts grid (side by side)
        Lucid.div_ [class_ $ do { base ["grid", "grid-cols-1", Tokens.gap4, Tokens.mb4]; tablet ["grid-cols-2"] }] $ do
          chartPanel
            "Listeners"
            [("Peak", show analytics.listeners.peak), ("Avg", show analytics.listeners.avg)]
            (chartCanvas "listeners-chart" analytics.listeners.series)
          chartPanel
            "Archive Plays"
            [("Total", show analytics.archivePlays.total)]
            (chartCanvas "plays-chart" analytics.archivePlays.series)

        -- Top episodes list
        rankedPanel "Top Episodes" "No episode plays in this period." $
          [ rankedRow (show ep.rank) (Lucid.a_ [Lucid.href_ ep.url, class_ $ base [Tokens.linkText]] (Lucid.toHtml ep.title)) (show ep.plays)
          | ep <- analytics.topEpisodes
          ]

        -- Listening by weekday and hour, and newsletter growth
        Lucid.div_ [class_ $ do { base ["grid", "grid-cols-1", Tokens.gap4, Tokens.mt4]; tablet ["grid-cols-2"] }] $ do
          heatmapPanel analytics.listenerHeatmap
          newsletterPanel analytics.newsletter

        -- Top shows, and Google Analytics rollups: referrers, countries, cities
        Lucid.div_ [class_ $ do { base ["grid", "grid-cols-1", Tokens.gap4, Tokens.mt4]; tablet ["grid-cols-2"]; desktop ["grid-cols-4"] }] $ do
          topShowsPanel analytics.topShows
          topDimensionPanel "Top Referrers" analytics.topReferrers
          topDimensionPanel "Top Countries" analytics.topCountries
          topDimensionPanel "Top Cities" analytics.topCities

    -- Alpine component + Chart.js initialization script
    Lucid.script_ [] (analyticsScript (rootLink $ staticAssetLink "chart.min.js"))
  where
    -- The live listener count from Icecast, as summary text.
    liveCount :: Lucid.Html ()
    liveCount =
      TopBar.summary
        [Lucid.toHtml ("Live listeners: " <> maybe "not available" (show @Int64) mCurrentListeners)]

    -- One button for each range, and the refresh button.
    rangeControls :: Lucid.Html ()
    rangeControls = do
      forM_ [minBound .. maxBound] (rangeButton range)
      TopBar.buttonWith (Button.pageLink (rangeHref range) . Button.with (mainContentLoad (rangeUri range))) "Refresh"

-- | A panel of the page: a detail card with a title. The right side of the
-- title line holds the numbers of the panel.
panel ::
  -- | The title
  Text ->
  -- | The numbers: each one is a label and a value
  [(Text, String)] ->
  Lucid.Html () ->
  Lucid.Html ()
panel title stats content =
  Card.card Card.Detail [] $ do
    Lucid.div_ [class_ $ base ["flex", "justify-between", "items-baseline", Tokens.gap4, "mb-3"]] $ do
      Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold]] (Lucid.toHtml title)
      Lucid.div_ [class_ $ base ["flex", "items-center", Tokens.gap4, Tokens.textSm]] $
        forM_ stats $ \(name, value) ->
          Lucid.span_ [] $ do
            Lucid.span_ [class_ $ base [Tokens.fgMuted]] (Lucid.toHtml (name <> ": "))
            Lucid.span_ [class_ $ base [Tokens.fontBold]] (Lucid.toHtml value)
    content

-- | A panel with a chart.
chartPanel :: Text -> [(Text, String)] -> Lucid.Html () -> Lucid.Html ()
chartPanel title stats canvas = panel title stats $ Lucid.div_ [class_ $ base ["h-36"]] canvas

-- | A panel with a ranked list. A list with no rows shows the given text.
rankedPanel ::
  -- | The title
  Text ->
  -- | The text for a list with no rows
  Text ->
  -- | The rows, from 'rankedRow'
  [Lucid.Html ()] ->
  Lucid.Html ()
rankedPanel title emptyText rows =
  panel title [] $ case rows of
    [] -> Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] (Lucid.toHtml emptyText)
    _ -> sequence_ rows

-- | A row of a ranked list: the rank, the name, and the count.
rankedRow ::
  -- | The rank
  String ->
  -- | The name
  Lucid.Html () ->
  -- | The count
  String ->
  Lucid.Html ()
rankedRow rank name count =
  Lucid.div_ [class_ $ base ["flex", "justify-between", Tokens.textSm, "mb-1"]] $ do
    Lucid.span_ [class_ $ base ["truncate", "pr-2"]] $ do
      Lucid.span_ [class_ $ base [Tokens.fgMuted]] (Lucid.toHtml (rank <> ". "))
      name
    Lucid.span_ [class_ $ base [Tokens.fontBold, Tokens.infoText]] (Lucid.toHtml count)

-- | Render a chart canvas with its series as JSON in @data-chart@.
chartCanvas ::
  -- | The id and the Alpine ref of the canvas
  Text ->
  ChartSeries ->
  Lucid.Html ()
chartCanvas canvasId chartSeries =
  Lucid.canvas_
    [ Lucid.id_ canvasId,
      xRef_ canvasId,
      Lucid.data_ "chart" (Lazy.toStrict (Aeson.encodeToLazyText chartSeries))
    ]
    mempty

-- | Render the average live listeners for each weekday and hour as a grid.
-- A darker cell has more listeners. A cell with no snapshots has only a
-- border.
heatmapPanel :: Heatmap -> Lucid.Html ()
heatmapPanel heatmap =
  panel "Listeners by Hour (PT)" [] $ do
    -- The grid and a cell with data keep an inline style. The columns are
    -- the geometry of the grid, and the opacity of a cell is its data.
    Lucid.div_
      [ class_ $ base ["grid", Tokens.textXs, Tokens.fgMuted],
        Lucid.style_ "grid-template-columns: 2.5rem repeat(24, minmax(0, 1fr)); gap: 2px;"
      ]
      $ do
        Lucid.div_ [] mempty
        forM_ [0 .. 23 :: Int] $ \hour ->
          Lucid.div_ [] $ if hour `mod` 6 == 0 then Lucid.toHtml (show hour) else mempty
        forM_ (zip weekdayLabels heatmap.cells) $ \(day, row) -> do
          Lucid.div_ [] (Lucid.toHtml day)
          forM_ (zip [0 :: Int ..] row) (uncurry (heatmapCell day))
    case values of
      [] -> Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, "mt-2"]] "No data in this period."
      _ -> mempty
  where
    values = catMaybes (concat heatmap.cells)
    maxValue = if null values then 0 else maximum values
    heatmapCell day hour = \case
      Nothing ->
        Lucid.div_ [class_ $ base ["h-3.5", "border", Tokens.borderMuted]] mempty
      Just value ->
        Lucid.div_
          [ Lucid.style_ [i|height: 14px; background: var(--theme-info); opacity: #{levelOpacity (heatmapLevel value maxValue)};|],
            Lucid.title_ (Text.pack (printf "%s %02d:00 \183 %.1f" day hour value))
          ]
          mempty

-- | The weekday labels of the heatmap rows, from Monday to Sunday.
weekdayLabels :: [String]
weekdayLabels = ["Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]

-- | The opacity of a heatmap cell for a shade from 'heatmapLevel'.
levelOpacity :: Int -> Text
levelOpacity = \case
  0 -> "0.08"
  1 -> "0.25"
  2 -> "0.45"
  3 -> "0.7"
  _ -> "1"

-- | Render the newsletter growth chart with the total and the new signups.
newsletterPanel :: NewsletterData -> Lucid.Html ()
newsletterPanel nl =
  panel "Newsletter" [("Total", show nl.total), ("New", show nl.new)] $ do
    Lucid.div_ [class_ $ base ["h-36"]] $
      chartCanvas "newsletter-chart" nl.series
    when (nl.total == 0) $
      Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] "No data in this period."

-- | Render the top shows by archive plays.
topShowsPanel :: [TopShowEntry] -> Lucid.Html ()
topShowsPanel rows =
  rankedPanel "Top Shows" "No episode plays in this period." $
    [ rankedRow (show row.rank) (Lucid.a_ [Lucid.href_ row.url, class_ $ base [Tokens.linkText]] (Lucid.toHtml row.title)) (show row.plays)
    | row <- rows
    ]

-- | Render a top-N table panel for one Google Analytics dimension.
topDimensionPanel :: Text -> [TopDimensionEntry] -> Lucid.Html ()
topDimensionPanel heading rows =
  rankedPanel heading "No data in this period." $
    [ rankedRow (show row.rank) (Lucid.toHtml row.label) (show row.sessions)
    | row <- rows
    ]

-- | Render a time range button: a small button of the top bar. The button
-- for the current range is a primary button.
rangeButton ::
  -- | The current range
  AnalyticsRange ->
  -- | The range of this button
  AnalyticsRange ->
  Lucid.Html ()
rangeButton current value =
  TopBar.buttonWith
    (state . Button.pageLink (rangeHref value) . Button.with (swap (rangeUri value)))
    (Lucid.toHtml (toUrlPiece value))
  where
    swap
      | value == current = mainContentLoad
      | otherwise = mainContentSwap
    state
      | value == current = Button.primary
      | otherwise = id

-- | The URI of the page for a range.
--
-- A button for another range swaps the main content with 'mainContentSwap',
-- which pushes the URL, so the range is in the browser history. The button
-- for the current range and the refresh link use 'mainContentLoad', which
-- does not push the URL, because the URL is the same.
rangeUri :: AnalyticsRange -> Links.URI
rangeUri value = Links.linkURI $ dashboardAnalyticsLinks.get (Just value)

-- | The URL of the page for a range.
rangeHref :: AnalyticsRange -> Text
rangeHref value = [i|/#{rangeUri value}|]

-- | The Alpine.js + Chart.js initialization script.
analyticsScript :: Text -> Text
analyticsScript chartJsUrl =
  [i|
function analyticsDashboard() {
  // Store Chart.js instances outside Alpine's reactive scope to avoid
  // infinite recursion from Alpine proxying Chart internals.
  let listenersChart = null;
  let playsChart = null;
  let newsletterChart = null;

  return {
    error: '',

    async init() {
      try {
        await this.ensureChartJs();
        await this.$nextTick();
        // An HTMX swap can remove this component while Chart.js loads.
        if (!this.$el.isConnected) return;
        this.createCharts();
      } catch (e) {
        this.error = 'Failed to initialize charts';
        console.error('Analytics init error:', e);
      }
    },

    destroy() {
      listenersChart?.destroy();
      playsChart?.destroy();
      newsletterChart?.destroy();
      listenersChart = null;
      playsChart = null;
      newsletterChart = null;
    },

    // Each swap defines this function again, so the load promise is on
    // window. A component that starts while the script loads waits for the
    // same load.
    ensureChartJs() {
      if (typeof Chart !== 'undefined') return Promise.resolve();
      window.kpbjChartJs ??= new Promise((resolve, reject) => {
        const s = document.createElement('script');
        s.src = '#{chartJsUrl}';
        s.onload = resolve;
        s.onerror = (e) => {
          window.kpbjChartJs = null;
          reject(e);
        };
        document.head.appendChild(s);
      });
      return window.kpbjChartJs;
    },

    createCharts() {
      const lCanvas = this.$refs['listeners-chart'];
      const pCanvas = this.$refs['plays-chart'];
      const nCanvas = this.$refs['newsletter-chart'];
      if (!lCanvas || !pCanvas || !nCanvas) {
        throw new Error('Chart canvas elements not found in DOM');
      }
      const listeners = JSON.parse(lCanvas.dataset.chart);
      const plays = JSON.parse(pCanvas.dataset.chart);
      const newsletter = JSON.parse(nCanvas.dataset.chart);

      const style = getComputedStyle(document.documentElement);
      const info = style.getPropertyValue('--theme-info').trim();
      const fgMuted = style.getPropertyValue('--theme-fg-muted').trim();
      const borderMuted = style.getPropertyValue('--theme-border-muted').trim();
      const bg = style.getPropertyValue('--theme-bg').trim();
      const fg = style.getPropertyValue('--theme-fg').trim();
      const border = style.getPropertyValue('--theme-border').trim();

      const commonOptions = {
        responsive: true,
        maintainAspectRatio: false,
        plugins: {
          legend: { display: false },
          tooltip: {
            backgroundColor: bg,
            titleColor: fg,
            bodyColor: fg,
            borderColor: border,
            borderWidth: 1,
            titleFont: { family: 'ui-monospace, monospace' },
            bodyFont: { family: 'ui-monospace, monospace' },
          }
        },
        scales: {
          x: {
            type: 'category',
            ticks: {
              color: fgMuted,
              font: { family: 'ui-monospace, monospace', size: 10 },
              maxTicksLimit: 12,
              maxRotation: 0,
            },
            grid: { display: false },
          },
          y: {
            beginAtZero: true,
            ticks: { color: fgMuted, font: { family: 'ui-monospace, monospace', size: 10 } },
            grid: { color: borderMuted + '26' },
          }
        }
      };

      listenersChart = new Chart(lCanvas, {
        type: 'line',
        data: {
          labels: listeners.labels,
          datasets: [{
            data: listeners.values,
            borderColor: info,
            backgroundColor: info + '1a',
            fill: true,
            borderWidth: 1.5,
            pointRadius: 0,
            tension: 0.1
          }]
        },
        options: commonOptions,
      });

      playsChart = new Chart(pCanvas, {
        type: 'bar',
        data: {
          labels: plays.labels,
          datasets: [{
            data: plays.values,
            backgroundColor: info + 'b3'
          }]
        },
        options: commonOptions,
      });

      newsletterChart = new Chart(nCanvas, {
        type: 'line',
        data: {
          labels: newsletter.labels,
          datasets: [{
            data: newsletter.values,
            borderColor: info,
            borderWidth: 1.5,
            pointRadius: 0,
            stepped: true
          }]
        },
        options: { ...commonOptions, scales: { ...commonOptions.scales, y: { ...commonOptions.scales.y, beginAtZero: false } } },
      });
    }
  };
}
|]
