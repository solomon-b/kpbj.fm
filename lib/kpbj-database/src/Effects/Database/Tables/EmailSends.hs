{-# LANGUAGE QuasiQuotes #-}

-- | Database queries for @email_sends@.
--
-- The table has one row for each email send attempt. It is append-only. It
-- holds no email body. The email library writes the rows, and the dashboard
-- reads them.
module Effects.Database.Tables.EmailSends
  ( -- * Id Type
    Id (..),

    -- * Status
    Status (..),
    statusText,
    parseStatus,

    -- * Model
    Model (..),

    -- * Insert Type
    Insert (..),

    -- * Count Row
    CountRow (..),

    -- * Queries
    insert,
    getPage,
    countAll,
    getLabels,
    getCounts,
  )
where

--------------------------------------------------------------------------------

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text.Display (Display (..))
import Data.Time (UTCTime)
import GHC.Generics (Generic)
import Hasql.Decoders qualified as Decoders
import Hasql.Encoders qualified as Encoders
import Hasql.Interpolate (DecodeRow, DecodeValue (..), EncodeValue (..), OneColumn (..), interp, sql)
import Hasql.Statement qualified as Hasql

--------------------------------------------------------------------------------
-- Id Type

-- | Newtype wrapper for email send primary keys.
newtype Id = Id {unId :: Int64}
  deriving stock (Generic)
  deriving anyclass (DecodeRow)
  deriving newtype (Show, Eq, Ord, Display, DecodeValue, EncodeValue)

--------------------------------------------------------------------------------
-- Status

-- | The outcome of one send attempt.
data Status
  = -- | The mail server accepted the email
    Sent
  | -- | The send failed with an error
    Failed
  | -- | The send did not finish in time
    Timeout
  | -- | The library chose not to send the email
    Skipped
  deriving stock (Eq, Show, Enum, Bounded)

-- | The text of a status in the @status@ column.
statusText :: Status -> Text
statusText = \case
  Sent -> "sent"
  Failed -> "failed"
  Timeout -> "timeout"
  Skipped -> "skipped"

-- | The inverse of 'statusText'. Other text gives 'Nothing'.
parseStatus :: Text -> Maybe Status
parseStatus = \case
  "sent" -> Just Sent
  "failed" -> Just Failed
  "timeout" -> Just Timeout
  "skipped" -> Just Skipped
  _ -> Nothing

instance DecodeValue Status where
  decodeValue = Decoders.enum parseStatus

instance EncodeValue Status where
  encodeValue = Encoders.enum statusText

--------------------------------------------------------------------------------
-- Model

-- | Database Model for a row in @email_sends@.
data Model = Model
  { mId :: Id,
    mLabel :: Text,
    mRecipient :: Text,
    mSubject :: Text,
    mStatus :: Status,
    mError :: Maybe Text,
    mFinishedAt :: UTCTime
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (DecodeRow)

-- | The display text has the id and the label. It has no address.
instance Display Model where
  displayBuilder m = displayBuilder (mId m) <> " - " <> displayBuilder (mLabel m)

--------------------------------------------------------------------------------
-- Insert Type

-- | Insert payload for one send attempt.
--
-- The database sets the id and the finish time.
data Insert = Insert
  { iLabel :: Text,
    iRecipient :: Text,
    iSubject :: Text,
    iStatus :: Status,
    iError :: Maybe Text
  }
  deriving stock (Generic, Show, Eq)

--------------------------------------------------------------------------------
-- Count Row

-- | The number of sends with one label and one status.
data CountRow = CountRow
  { crLabel :: Text,
    crStatus :: Status,
    -- | Sends in the 24 hours before the given time
    crLast24h :: Int64,
    -- | Sends in the 7 days before the given time
    crLast7d :: Int64
  }
  deriving stock (Generic, Show, Eq)
  deriving anyclass (DecodeRow)

instance Display CountRow where
  displayBuilder c = displayBuilder (crLabel c) <> " - " <> displayBuilder (statusText (crStatus c))

--------------------------------------------------------------------------------
-- Queries

-- | Insert one send attempt.
insert :: Insert -> Hasql.Statement () ()
insert Insert {..} =
  interp
    False
    [sql|
      INSERT INTO email_sends (label, recipient, subject, status, error)
      VALUES (#{iLabel}, #{iRecipient}, #{iSubject}, #{iStatus}, #{iError})
    |]

-- | Fetch a page of sends, newest first.
--
-- 'Nothing' skips a filter. The search matches a part of the recipient or of
-- the subject, and it ignores case.
getPage ::
  -- | Label filter
  Maybe Text ->
  -- | Status filter
  Maybe Status ->
  -- | Search text
  Maybe Text ->
  -- | Limit
  Int64 ->
  -- | Offset
  Int64 ->
  Hasql.Statement () [Model]
getPage mLabel mStatus mSearch limit offset =
  interp
    False
    [sql|
      SELECT id, label, recipient, subject, status, error, finished_at
      FROM email_sends
      WHERE (#{mLabel}::text IS NULL OR label = #{mLabel})
        AND (#{mStatus}::text IS NULL OR status = #{mStatus})
        AND (#{mSearch}::text IS NULL
             OR recipient ILIKE '%' || #{mSearch} || '%'
             OR subject ILIKE '%' || #{mSearch} || '%')
      ORDER BY finished_at DESC, id DESC
      LIMIT #{limit} OFFSET #{offset}
    |]

-- | Count the sends that 'getPage' returns with the same filters.
countAll :: Maybe Text -> Maybe Status -> Maybe Text -> Hasql.Statement () Int64
countAll mLabel mStatus mSearch =
  maybe 0 getOneColumn
    <$> interp
      False
      [sql|
        SELECT COUNT(*)::INT8
        FROM email_sends
        WHERE (#{mLabel}::text IS NULL OR label = #{mLabel})
          AND (#{mStatus}::text IS NULL OR status = #{mStatus})
          AND (#{mSearch}::text IS NULL
               OR recipient ILIKE '%' || #{mSearch} || '%'
               OR subject ILIKE '%' || #{mSearch} || '%')
      |]

-- | Get each distinct label, sorted.
getLabels :: Hasql.Statement () [Text]
getLabels =
  fmap getOneColumn
    <$> interp
      False
      [sql|
        SELECT DISTINCT label
        FROM email_sends
        ORDER BY label
      |]

-- | Count the sends for each label and status in the 7 days before a time.
--
-- The argument is the current time. A label and status with no send in that
-- range has no row. The rows are sorted by label, then by status.
getCounts :: UTCTime -> Hasql.Statement () [CountRow]
getCounts now =
  interp
    False
    [sql|
      SELECT label,
             status,
             COUNT(*) FILTER (WHERE finished_at >= #{now} - INTERVAL '24 hours')::INT8,
             COUNT(*)::INT8
      FROM email_sends
      WHERE finished_at >= #{now} - INTERVAL '7 days'
        AND finished_at <= #{now}
      GROUP BY label, status
      ORDER BY label, status
    |]
