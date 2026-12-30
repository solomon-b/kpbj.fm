{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Notifications.New.Post.Handler
  ( handler,
    action,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.New.Post.Route (NewMessageForm (..), messageRoles)
import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import App.Auth.Roles (RoleAuth, Satisfies (..))
import App.Handler.Error (HandlerError, handleRedirectErrors, throwDatabaseError, throwValidationError)
import App.Monad (AppM)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Monad (when)
import Control.Monad.Trans (lift)
import Control.Monad.Trans.Except (ExceptT)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.List (find)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata (UserRole (..))
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Effects.Notifications (Audience, Notification (..), StaffMessageData (..), deliver, toRole, toShowHosts)
import Log qualified
import Servant qualified
import Utils (fromRightM)

--------------------------------------------------------------------------------

-- | The most characters in a title.
titleLimit :: Int
titleLimit = 200

-- | The most characters in a body.
bodyLimit :: Int
bodyLimit = 5000

-- | The audience that the form selects. A show id is not checked yet.
data Choice
  = AllHosts
  | OneRole UserRole
  | ShowHosts Shows.Id

--------------------------------------------------------------------------------

-- | Handler for POST /dashboard/notifications/new.
handler ::
  Satisfies 'UserMetadata.Staff RoleAuth ->
  NewMessageForm ->
  AppM (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
handler (Satisfies _ auth) form =
  handleRedirectErrors "Send message" dashboardNotificationsLinks.newGet $ do
    count <- action auth.raMetadata form
    Log.logInfo "Sent a staff message" $
      Aeson.object
        [ "sender_id" .= UserMetadata.mUserId auth.raMetadata,
          "recipients" .= count
        ]
    let flash = FlashMessage Success "Message sent" [i|The message went to #{recipients count}.|]
    pure $
      Servant.addHeader inboxUrl $
        Servant.addHeader (flashCookie (Just flash)) Servant.NoContent
  where
    inboxUrl :: Text
    inboxUrl = rootLink (dashboardNotificationsLinks.list False Nothing)

    recipients :: Int64 -> Text
    recipients = \case
      1 -> "1 user"
      count -> [i|#{count} users|]

-- | Validate the form and send the message. The result is the number of
-- recipients.
--
-- The checks run in this order: the title and the body, the audience, and
-- the show. An audience with no users is a validation error, and no row is
-- written.
action ::
  -- | The staff member who sends the message
  UserMetadata.Model ->
  NewMessageForm ->
  ExceptT HandlerError AppM Int64
action sender form = do
  (title, body) <- either throwValidationError pure (validateMessage form)
  audience <- toAudience =<< either throwValidationError pure (parseChoice form)
  count <-
    fromRightM throwDatabaseError . lift $
      deliver audience $
        StaffMessage
          StaffMessageData
            { smdTitle = title,
              smdBody = body,
              smdSenderName = display (UserMetadata.mDisplayName sender)
            }
  when (count == 0) $
    throwValidationError "This audience has no users."
  pure count

--------------------------------------------------------------------------------

-- | The title and the body, with the white space at the ends removed. The
-- body keeps its inner line breaks, as @\\n@. The limits count characters
-- after these changes.
validateMessage :: NewMessageForm -> Either Text (Text, Text)
validateMessage form
  | Text.null title = Left "Enter a title."
  | Text.null body = Left "Enter a message."
  | Text.length title > titleLimit = Left [i|The title has a limit of #{titleLimit} characters.|]
  | Text.length body > bodyLimit = Left [i|The message has a limit of #{bodyLimit} characters.|]
  | otherwise = Right (title, body)
  where
    title :: Text
    title = Text.strip (nmfTitle form)

    body :: Text
    body = Text.strip (Text.replace "\r\n" "\n" (nmfBody form))

-- | Read the audience of the form. A role must be one of 'messageRoles'.
parseChoice :: NewMessageForm -> Either Text Choice
parseChoice form = case nmfAudience form of
  "all_hosts" -> Right AllHosts
  "role" -> maybe (Left "Select a role.") (Right . OneRole) (parseRole =<< nmfRole form)
  "show" -> maybe (Left "Select a show.") (Right . ShowHosts . Shows.Id) (nmfShowId form)
  _ -> Left "Select an audience."
  where
    parseRole :: Text -> Maybe UserRole
    parseRole text = find ((== text) . display) messageRoles

-- | Build the audience. A show must exist and be active.
toAudience :: Choice -> ExceptT HandlerError AppM Audience
toAudience = \case
  AllHosts -> pure (toRole Host)
  OneRole role -> pure (toRole role)
  ShowHosts showId -> do
    found <- fromRightM throwDatabaseError $ execQuery (Shows.getShowById showId)
    case found of
      Just activeShow | activeShow.status == Shows.Active -> pure (toShowHosts showId)
      _ -> throwValidationError "Select a show."
