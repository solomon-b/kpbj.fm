{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Events.Get.Handler (handler, action, EventListViewData (..)) where

--------------------------------------------------------------------------------

import API.Dashboard.Events.Get.Templates.Page (itemsFragment, template)
import API.Links (apiLinks)
import API.Types
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import App.Pagination (isAppendRequest)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (fromMaybe)
import Domain.Types.HxRequest (HxRequest, foldHxReq)
import Domain.Types.Limit (Limit)
import Domain.Types.Offset (Offset)
import Domain.Types.Page (Page (..), pageWindow, paginate)
import Domain.Types.PageNumber (PageNumber)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Events qualified as Events
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | All data needed to render the events list page.
data EventListViewData = EventListViewData
  { elvUserMetadata :: UserMetadata.Model,
    elvPage :: Page Events.Model
  }

-- | Business logic: pagination setup and fetch events.
action ::
  UserMetadata.Model ->
  Maybe PageNumber ->
  ExceptT HandlerError AppM EventListViewData
action userMetadata maybePage = do
  -- 1. Set up pagination
  let page = fromMaybe 1 maybePage
      pageSize = 20 :: Limit
      (limit, offset) = pageWindow pageSize page

  -- 2. Fetch events
  allEvents <- fetchEvents limit offset

  pure
    EventListViewData
      { elvUserMetadata = userMetadata,
        elvPage = paginate pageSize page allEvents
      }

-- | Servant handler: thin glue composing action + render with dashboard chrome.
handler ::
  Maybe PageNumber ->
  Satisfies 'UserMetadata.Staff RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  AppM (Lucid.Html ())
handler maybePage (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) =
  handleHtmlErrors "Events list" apiLinks.rootGet $ do
    vd <- action auth.raMetadata maybePage
    if isAppendRequest hxRequest vd.elvPage.pageNumber
      then pure $ itemsFragment vd.elvPage
      else do
        let eventsTemplate = template vd.elvPage
        lift $
          renderDashboardPage
            hxRequest
            mFlash
            vd.elvUserMetadata
            NoShow
            NavEvents
            eventsTemplate

fetchEvents :: Limit -> Offset -> ExceptT HandlerError AppM [Events.Model]
fetchEvents limit offset =
  fromRightM throwDatabaseError $
    execQuery (Events.getAllEvents limit offset)
