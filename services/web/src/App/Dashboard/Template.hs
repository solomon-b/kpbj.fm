-- | Render a dashboard page inside the dashboard frame.
module App.Dashboard.Template
  ( renderDashboardPage,
    renderDashboardTemplate,
    renderDashboardNarrowTemplate,
  )
where

--------------------------------------------------------------------------------

import App.Dashboard.CurrentShow (fetchDashboardShows)
import App.Dashboard.Page (Page, narrow, page)
import App.Dashboard.ShowContext (ShowContext (..))
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav)
import Component.DashboardFrame qualified as DashboardFrame
import Component.Flash (FlashMessage)
import Control.Monad.Reader (asks)
import Data.Has (getter)
import Domain.Types.HxRequest (HxRequest (..))
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified

--------------------------------------------------------------------------------

-- | Render a dashboard page that supplies nothing for the top bar.
--
-- The top bar still shows, with the show selector and the back link.
renderDashboardTemplate ::
  HxRequest ->
  -- | The flash message of the request, from 'App.Flash.ReadFlash'. Only a
  -- full page shows it.
  Maybe FlashMessage ->
  UserMetadata.Model ->
  ShowContext ->
  DashboardNav ->
  -- | The body of the page
  Lucid.Html () ->
  AppM (Lucid.Html ())
renderDashboardTemplate hxRequest mFlash userMetadata showContext activeNav body =
  renderDashboardPage hxRequest mFlash userMetadata showContext activeNav (page mempty body)

-- | Render a form or a detail page that supplies nothing for the top bar.
--
-- The body is in a narrow column in the center, so the fields and the lines
-- of text stay short on a wide window. Use 'renderDashboardTemplate' for a
-- list, a table, or a report.
renderDashboardNarrowTemplate ::
  HxRequest ->
  -- | The flash message of the request, from 'App.Flash.ReadFlash'. Only a
  -- full page shows it.
  Maybe FlashMessage ->
  UserMetadata.Model ->
  ShowContext ->
  DashboardNav ->
  -- | The body of the page
  Lucid.Html () ->
  AppM (Lucid.Html ())
renderDashboardNarrowTemplate hxRequest mFlash userMetadata showContext activeNav body =
  renderDashboardPage hxRequest mFlash userMetadata showContext activeNav (narrow (page mempty body))

-- | Render a dashboard page.
--
-- A full page request gets the dashboard frame. An HTMX request gets the
-- body, and the sidebar navigation and the top bar out of band. The body of
-- a page about a show has the cookie script in front of it.
--
-- The top bar needs the options of the show selector only for a page about a
-- show, so only that case runs the query. It runs for both request types.
--
-- The template of the page builds the 'Page'. A handler does not build a
-- part of the top bar.
renderDashboardPage ::
  HxRequest ->
  -- | The flash message of the request, from 'App.Flash.ReadFlash'. Only a
  -- full page shows it.
  Maybe FlashMessage ->
  UserMetadata.Model ->
  ShowContext ->
  DashboardNav ->
  Page ->
  AppM (Lucid.Html ())
renderDashboardPage hxRequest mFlash userMetadata showContext activeNav templateContent = do
  selectorShows <- case showContext of
    NoShow -> pure []
    ForShow _ -> fetchDashboardShows userMetadata
  case hxRequest of
    IsHxRequest ->
      pure $
        DashboardFrame.htmxResponse
          userMetadata
          showContext
          selectorShows
          activeNav
          templateContent
    IsNotHxRequest -> do
      mGoogleAnalyticsId <- asks getter
      DashboardFrame.loadDashboardFrame
        mGoogleAnalyticsId
        userMetadata
        mFlash
        showContext
        selectorShows
        activeNav
        templateContent
