{-# LANGUAGE OverloadedRecordDot #-}

module API.Dashboard.Notifications.Status.Get.Handler
  ( handler,
    action,
    Status (..),
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.Status.Get.Templates (Status (..), template)
import App.Common (getUserInfo)
import App.Handler.Error (HandlerError, throwDatabaseError)
import App.Monad (AppM)
import App.Notifications (hasNotifications)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Text (Text)
import Domain.Types.Cookie (Cookie)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (decodeRows)
import Log qualified
import Lucid qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | The most floats that show at one time.
floatLimit :: Int64
floatLimit = 3

-- | Handler for GET /dashboard/notifications/status.
--
-- The route has no gate (see the route). With no user, or with a user whose
-- effective role is below @Host@, the handler gives the quiet answer. It
-- also gives the quiet answer after a database error, and it writes a log
-- line. It never answers with a redirect or an error status.
handler ::
  Maybe Cookie ->
  AppM (Servant.Headers '[Servant.Header "HX-Reswap" Text] (Lucid.Html ()))
handler cookie =
  getUserInfo cookie >>= \case
    Just (_, metadata)
      | hasNotifications metadata ->
          runExceptT (action metadata.mUserId) >>= \case
            Right status -> pure $ Servant.noHeader (template status)
            Left err -> do
              Log.logAttention "Notification status failed" $
                Aeson.object ["user_id" .= metadata.mUserId, "error" .= show err]
              pure quiet
    _ -> pure quiet

-- | The answer that changes nothing on the page: no body, and
-- @HX-Reswap: none@.
quiet :: Servant.Headers '[Servant.Header "HX-Reswap" Text] (Lucid.Html ())
quiet = Servant.addHeader "none" mempty

-- | The unread count, the floats, and the number of other unclosed
-- notifications of the user.
--
-- The floats are the 3 newest rows with no @closed_at@ that decode. 'sMore'
-- is the unclosed count minus the number of rows that the query returned,
-- before the decode. A row that does not decode thus gets no float, and it
-- does not count in 'sMore'. The count and the rows come from two
-- statements, so 'sMore' has 0 as its lower limit.
action :: User.Id -> ExceptT HandlerError AppM Status
action userId = do
  counts <- fromRightM throwDatabaseError $ execQuery (Notifications.getCounts userId)
  rows <- fromRightM throwDatabaseError $ execQuery (Notifications.getUnclosed userId floatLimit)
  floats <- lift $ decodeRows rows
  pure
    Status
      { sUnread = Notifications.cUnread counts,
        sFloats = floats,
        sMore = max 0 (Notifications.cUnclosed counts - fromIntegral (length rows))
      }
