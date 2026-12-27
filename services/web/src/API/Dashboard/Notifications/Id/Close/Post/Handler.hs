{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Notifications.Id.Close.Post.Handler
  ( handler,
    action,
  )
where

--------------------------------------------------------------------------------

import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Error (HandlerError, handleBannerErrors, throwDatabaseError, throwNotFound)
import App.Monad (AppM)
import App.Notifications (changedEvent)
import Control.Monad.Trans.Except (ExceptT)
import Data.Text (Text)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | Handler for POST /dashboard/notifications/:notificationId/close.
--
-- The response has no body. The float removes itself with the swap
-- @delete@. The @HX-Trigger@ header makes the top bar load the status again,
-- so the next notification gets a float.
handler ::
  Notifications.Id ->
  Satisfies 'UserMetadata.Host RoleAuth ->
  AppM (Servant.Headers '[Servant.Header "HX-Trigger" Text] (Lucid.Html ()))
handler notificationId (Satisfies _ auth) =
  fmap (Servant.addHeader changedEvent) $
    handleBannerErrors "Notification close" $ do
      action (UserMetadata.mUserId auth.raMetadata) notificationId
      pure mempty

-- | Set @closed_at@ of one notification of the user. @read_at@ does not
-- change.
--
-- A notification that the user did not get gives "not found".
action ::
  User.Id ->
  Notifications.Id ->
  ExceptT HandlerError AppM ()
action userId notificationId =
  fromRightM throwDatabaseError (execQuery (Notifications.markClosed userId notificationId))
    >>= maybe (throwNotFound "Notification") (const (pure ()))
