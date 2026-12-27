{-# LANGUAGE QuasiQuotes #-}

-- | Database queries for @notifications@ and @notification_recipients@.
--
-- A row in @notifications@ is one event. A row in @notification_recipients@ is
-- the state of that event for one user. The kinds are defined in code, so the
-- database does not check them.
module Effects.Database.Tables.Notifications
  ( -- * Id Type
    Id (..),

    -- * Model
    Model (..),

    -- * Counts
    Counts (..),

    -- * Queries
    insert,
    getInbox,
    getUnclosed,
    getCounts,
    markClosed,
    markRead,
    markAllRead,
    deleteOlderThan,
    countOlderThan,
  )
where

--------------------------------------------------------------------------------

import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text.Display (Display (..), display)
import Data.Time (UTCTime)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata (UserRole)
import GHC.Generics (Generic)
import Hasql.Interpolate (DecodeRow, DecodeValue, EncodeValue, OneColumn (..), OneRow (..), interp, sql)
import Hasql.Statement qualified as Hasql
import OrphanInstances.Rel8 ()
import Servant qualified

--------------------------------------------------------------------------------
-- Id Type

-- | Newtype wrapper for notification primary keys.
newtype Id = Id {unId :: Int64}
  deriving stock (Generic)
  deriving anyclass (DecodeRow)
  deriving newtype (Show, Eq, Ord, Display, DecodeValue, EncodeValue)
  deriving newtype (Servant.ToHttpApiData, Servant.FromHttpApiData)

--------------------------------------------------------------------------------
-- Model

-- | One event, with the state of the event for one user.
data Model = Model
  { mId :: Id,
    mKind :: Text,
    mPayload :: Aeson.Value,
    mCreatedAt :: UTCTime,
    -- | The time when the user closed the floating card
    mClosedAt :: Maybe UTCTime,
    -- | The time when the user read the event
    mReadAt :: Maybe UTCTime
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (DecodeRow)

instance Display Model where
  displayBuilder m = displayBuilder (mId m) <> " - " <> displayBuilder (mKind m)

--------------------------------------------------------------------------------
-- Counts

-- | The number of events of one user.
data Counts = Counts
  { -- | Events with no @read_at@
    cUnread :: Int64,
    -- | Events with no @closed_at@
    cUnclosed :: Int64,
    -- | All events
    cTotal :: Int64
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (DecodeRow)

instance Display Counts where
  displayBuilder c =
    "unread "
      <> displayBuilder (cUnread c)
      <> ", unclosed "
      <> displayBuilder (cUnclosed c)
      <> ", total "
      <> displayBuilder (cTotal c)

--------------------------------------------------------------------------------
-- Queries

-- | Insert one event and its recipients. The result is the number of recipients.
--
-- A user is a recipient when the user is in one of the three lists and passes
-- the role filter. The event row exists only when there is at least one
-- recipient. The statement is one transaction.
--
-- The filter on the user is the SQL form of @effectiveRole@ in
-- @App.Auth.Roles@. It leaves out a deleted user and a suspended user. It
-- leaves out a user with a role below @Host@.
--
-- The role list holds the roles as given. The caller expands a role.
insert ::
  -- | Kind
  Text ->
  -- | Payload
  Aeson.Value ->
  -- | Users to notify
  [User.Id] ->
  -- | Roles to notify
  [UserRole] ->
  -- | Shows whose active hosts to notify
  [Shows.Id] ->
  Hasql.Statement () Int64
insert kind payload userIds roles showIds =
  maybe 0 getOneColumn
    <$> interp
      False
      [sql|
        WITH recipients AS (
          SELECT u.id
          FROM users u
          JOIN user_metadata um ON um.user_id = u.id
          WHERE u.deleted_at IS NULL
            AND u.suspension_status = 'NotSuspended'
            AND um.user_role IN ('Host', 'Staff', 'Admin')
            AND ( u.id = ANY(#{userIds})
               OR um.user_role::text = ANY(#{roleTexts})
               OR EXISTS (SELECT 1 FROM show_hosts sh
                          WHERE sh.user_id = u.id
                            AND sh.left_at IS NULL
                            AND sh.show_id = ANY(#{showIds})) )
        ),
        event AS (
          INSERT INTO notifications (kind, payload)
          SELECT #{kind}, #{payload} WHERE EXISTS (SELECT 1 FROM recipients)
          RETURNING id
        ),
        rows AS (
          INSERT INTO notification_recipients (notification_id, user_id)
          SELECT event.id, recipients.id FROM event, recipients
          RETURNING 1
        )
        SELECT COUNT(*)::INT8 FROM rows
      |]
  where
    roleTexts = display <$> roles

-- | Get a page of the events of one user, newest first.
--
-- The cursor is the id of the last event of the page before. The page holds
-- only events with a lower id. With no cursor, the page starts at the newest
-- event. A change to the read state of an event on an earlier page does not
-- move the next page.
getInbox ::
  -- | User
  User.Id ->
  -- | Unread only
  Bool ->
  -- | Limit
  Int64 ->
  -- | Cursor: only events with an id below this id
  Maybe Id ->
  Hasql.Statement () [Model]
getInbox userId unreadOnly limit before =
  interp
    False
    [sql|
      SELECT n.id, n.kind, n.payload, n.created_at, nr.closed_at, nr.read_at
      FROM notification_recipients nr
      JOIN notifications n ON n.id = nr.notification_id
      WHERE nr.user_id = #{userId}
        AND (NOT #{unreadOnly} OR nr.read_at IS NULL)
        AND (#{before}::INT8 IS NULL OR nr.notification_id < #{before})
      ORDER BY nr.notification_id DESC
      LIMIT #{limit}
    |]

-- | Get the events of one user that have no @closed_at@, newest first.
getUnclosed ::
  -- | User
  User.Id ->
  -- | Limit
  Int64 ->
  Hasql.Statement () [Model]
getUnclosed userId limit =
  interp
    False
    [sql|
      SELECT n.id, n.kind, n.payload, n.created_at, nr.closed_at, nr.read_at
      FROM notification_recipients nr
      JOIN notifications n ON n.id = nr.notification_id
      WHERE nr.user_id = #{userId}
        AND nr.closed_at IS NULL
      ORDER BY nr.notification_id DESC
      LIMIT #{limit}
    |]

-- | Count the events of one user.
getCounts :: User.Id -> Hasql.Statement () Counts
getCounts userId =
  getOneRow
    <$> interp
      False
      [sql|
        SELECT COUNT(*) FILTER (WHERE read_at IS NULL)::INT8,
               COUNT(*) FILTER (WHERE closed_at IS NULL)::INT8,
               COUNT(*)::INT8
        FROM notification_recipients
        WHERE user_id = #{userId}
      |]
  where
    getOneRow (OneRow counts) = counts

-- | Close the floating card of one event for one user.
--
-- The first @closed_at@ stays. The result is 'Nothing' when the user has no
-- such event.
markClosed :: User.Id -> Id -> Hasql.Statement () (Maybe Model)
markClosed userId notificationId =
  interp
    False
    [sql|
      UPDATE notification_recipients nr
      SET closed_at = COALESCE(nr.closed_at, now())
      FROM notifications n
      WHERE n.id = nr.notification_id
        AND nr.user_id = #{userId}
        AND nr.notification_id = #{notificationId}
      RETURNING n.id, n.kind, n.payload, n.created_at, nr.closed_at, nr.read_at
    |]

-- | Read one event for one user. A read event is also closed.
--
-- The first @closed_at@ and the first @read_at@ stay. The result is 'Nothing'
-- when the user has no such event.
markRead :: User.Id -> Id -> Hasql.Statement () (Maybe Model)
markRead userId notificationId =
  interp
    False
    [sql|
      UPDATE notification_recipients nr
      SET closed_at = COALESCE(nr.closed_at, now()),
          read_at = COALESCE(nr.read_at, now())
      FROM notifications n
      WHERE n.id = nr.notification_id
        AND nr.user_id = #{userId}
        AND nr.notification_id = #{notificationId}
      RETURNING n.id, n.kind, n.payload, n.created_at, nr.closed_at, nr.read_at
    |]

-- | Read every event of one user.
markAllRead :: User.Id -> Hasql.Statement () ()
markAllRead userId =
  interp
    False
    [sql|
      UPDATE notification_recipients
      SET closed_at = COALESCE(closed_at, now()),
          read_at = COALESCE(read_at, now())
      WHERE user_id = #{userId}
        AND read_at IS NULL
    |]

-- | Delete the events that are older than a number of days.
--
-- The recipient rows go with them, through @ON DELETE CASCADE@.
deleteOlderThan ::
  -- | Days
  Int64 ->
  Hasql.Statement () ()
deleteOlderThan days =
  interp
    False
    [sql|
      DELETE FROM notifications
      WHERE created_at < now() - make_interval(days => (#{days})::INT4)
    |]

-- | Count the events that 'deleteOlderThan' deletes.
countOlderThan ::
  -- | Days
  Int64 ->
  Hasql.Statement () Int64
countOlderThan days =
  maybe 0 getOneColumn
    <$> interp
      False
      [sql|
        SELECT COUNT(*)::INT8
        FROM notifications
        WHERE created_at < now() - make_interval(days => (#{days})::INT4)
      |]
