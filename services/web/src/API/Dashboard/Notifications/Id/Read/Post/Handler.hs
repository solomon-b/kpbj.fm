{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Notifications.Id.Read.Post.Handler
  ( handler,
    action,
    readItem,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Get.Templates.Page (renderRow, summaryOob)
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Error (HandlerError, handleBannerErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import App.Notifications (changedEvent)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Item, decodeRows)
import Lucid qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Handler for POST /dashboard/notifications/:notificationId/read.
--
-- The response is the new row and the new summary, out of band. It shows no
-- success banner.
handler ::
  Notifications.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  AppM (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
handler notificationId (Satisfies _ auth) =
  fmap (Servant.addHeader changedEvent) $
    handleBannerErrors "Notification mark read" $ do
      (item, counts) <- action (UserMetadata.mUserId auth.raMetadata) notificationId
      pure $ do
        renderRow item
        summaryOob counts

-- | Mark one notification of the user read. Return it and the new counts.
action ::
  User.Id ->
  Notifications.Id ->
  ExceptT HandlerError AppM (Item, Notifications.Counts)
action userId notificationId = do
  item <- readItem userId notificationId
  counts <- fromRightM throwDatabaseError $ execQuery (Notifications.getCounts userId)
  pure (item, counts)

-- | Set @read_at@ and @closed_at@ of one notification of the user, and decode
-- it.
--
-- A notification that the user did not get and a row that does not decode
-- both give "not found".
readItem ::
  User.Id ->
  Notifications.Id ->
  ExceptT HandlerError AppM Item
readItem userId notificationId = do
  mModel <- fromRightM throwDatabaseError $ execQuery (Notifications.markRead userId notificationId)
  items <- lift $ decodeRows (maybeToList mModel)
  maybe (throwNotFound "Notification") pure (listToMaybe items)
