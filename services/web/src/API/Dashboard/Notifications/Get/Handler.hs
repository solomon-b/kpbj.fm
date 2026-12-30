{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Notifications.Get.Handler
  ( handler,
    renderInbox,
    loadPage,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Templates.ItemsFragment (renderItemsFragment)
import API.Dashboard.Notifications.Get.Templates.Page (template)
import API.Links (dashboardLinks)
import API.Types (DashboardRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..), effectiveRole)
import App.Dashboard.ShowContext (ShowContext (..))
import App.Dashboard.Template (renderDashboardPage)
import App.Handler.Error (HandlerError, handleHtmlErrors, throwDatabaseError)
import App.Monad (AppM)
import Component.DashboardFrame (DashboardNav (..))
import Component.Flash (FlashMessage)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Int (Int64)
import Data.List (unsnoc)
import Domain.Types.HxRequest (HxRequest (..), foldHxReq)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Item, decodeRows)
import Lucid qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Number of notifications per page.
pageSize :: Int64
pageSize = 50

-- | Handler for GET /dashboard/notifications.
--
-- An HTMX request with a cursor gets the rows of the next page. Every other
-- request gets the full inbox from the newest row.
handler ::
  Satisfies 'UserMetadata.Host RoleAuth ->
  Maybe FlashMessage ->
  Maybe HxRequest ->
  -- | Unread only
  Bool ->
  -- | Cursor: the id of the last row of the page before
  Maybe Notifications.Id ->
  AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) unreadOnly mBefore =
  handleHtmlErrors "Notifications inbox" dashboardLinks.home $
    case (hxRequest, mBefore) of
      (IsHxRequest, Just before) -> do
        (items, next) <- loadPage (UserMetadata.mUserId auth.raMetadata) unreadOnly (Just before)
        pure $ renderItemsFragment unreadOnly items next
      _ -> renderInbox hxRequest mFlash auth.raMetadata unreadOnly

-- | Load and render the first page of the inbox, with the dashboard frame.
--
-- The inbox route and the "Mark All Read" route both answer with it.
renderInbox ::
  HxRequest ->
  Maybe FlashMessage ->
  UserMetadata.Model ->
  -- | Unread only
  Bool ->
  ExceptT HandlerError AppM (Lucid.Html ())
renderInbox hxRequest mFlash userMetadata unreadOnly = do
  counts <- fromRightM throwDatabaseError $ execQuery (Notifications.getCounts userId)
  (items, next) <- loadPage userId unreadOnly Nothing
  lift $
    renderDashboardPage
      hxRequest
      mFlash
      userMetadata
      NoShow
      NavNotifications
      (template (effectiveRole userMetadata) counts unreadOnly items next)
  where
    userId :: User.Id
    userId = UserMetadata.mUserId userMetadata

-- | Load one page of the notifications of a user, with the cursor of the next
-- page. The cursor is 'Nothing' when no other page exists.
--
-- The cursor comes from the rows before the decode, because the decode drops
-- a bad row.
loadPage ::
  User.Id ->
  -- | Unread only
  Bool ->
  -- | Cursor of this page
  Maybe Notifications.Id ->
  ExceptT HandlerError AppM ([Item], Maybe Notifications.Id)
loadPage userId unreadOnly before = do
  models <- fromRightM throwDatabaseError $ execQuery (Notifications.getInbox userId unreadOnly (pageSize + 1) before)
  let (pageModels, rest) = splitAt (fromIntegral pageSize) models
  items <- lift $ decodeRows pageModels
  pure (items, nextCursor pageModels rest)

-- | The cursor of the next page: the id of the last row of this page, when
-- more rows follow.
nextCursor ::
  -- | The rows of this page
  [Notifications.Model] ->
  -- | The rows after this page
  [Notifications.Model] ->
  Maybe Notifications.Id
nextCursor pageModels rest
  | null rest = Nothing
  | otherwise = Notifications.mId . snd <$> unsnoc pageModels
