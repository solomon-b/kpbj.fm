{-# LANGUAGE UndecidableInstances #-}

-- | The notifications of the dashboard.
--
-- A 'Notification' is one event. Every source of an event builds a
-- 'Notification' and an 'Audience', and calls 'notify'. Every reader gets rows
-- from "Effects.Database.Tables.Notifications" and calls 'decodeRows'.
--
-- The codec law is
--
-- > decode (kindOf n) (encodePayload n) == Right n
--
-- An 'Audience' is a set of user ids, with union as the operation. 'mempty' is
-- the audience of nobody. A user who is in two parts of an audience gets one
-- row. A user whose effective role is below @Host@ gets no row. This includes
-- a suspended user and a deleted user.
--
-- The codec comes from the @Generic@ instance of 'Notification'. The kind
-- text is the name of the constructor in snake case. For example,
-- 'HostAssigned' is @host_assigned@. The codec has no case of its own for a
-- kind.
--
-- To add a kind of notification, follow these steps.
--
--   1. Add a record for the payload. Derive its @FromJSON@ instance and its
--      @ToJSON@ instance through 'Payload'.
--   2. Add one constructor to 'Notification'.
--   3. Add a generator for the constructor in @Test.Gen.Notifications@.
--      Nothing checks this step.
--   4. Fix the cases that the compiler then asks for, in @render@ and
--      @destination@ in @App.Notifications@.
--
-- The kind text and the JSON keys are the stored format. Do not change them
-- for a kind that is in use. A rename of a constructor changes its kind text.
module Effects.Notifications
  ( -- * Notification
    Notification (..),
    HostAssignedData (..),
    EpisodeMissingData (..),
    StaffMessageData (..),

    -- * Codec
    kindOf,
    encodePayload,
    decode,

    -- * Audience
    Audience,
    toUser,
    toUsers,
    toRole,
    toShowHosts,

    -- * Sending
    deliver,
    notify,

    -- * Reading
    Item (..),
    decodeRows,
  )
where

--------------------------------------------------------------------------------

import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Bifunctor (first)
import Data.Char (isLower, toLower)
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, TimeOfDay, UTCTime)
import Domain.Types.Slug (Slug)
import Effects.Database.Class (MonadDB, execStatement)
import Effects.Database.Tables.Notifications qualified as Notifications
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata (UserRole)
import GHC.Generics (C1, Constructor (..), D1, Generic (..), K1 (..), M1 (..), Rec0, S1, (:+:) (..))
import Hasql.Pool (UsageError)
import Log qualified

--------------------------------------------------------------------------------
-- Notification

-- | One event for the dashboard.
data Notification
  = HostAssigned HostAssignedData
  | EpisodeMissing EpisodeMissingData
  | StaffMessage StaffMessageData
  deriving stock (Eq, Show, Generic)

-- | A user became a host of a show.
data HostAssignedData = HostAssignedData
  { hadShowTitle :: Text,
    hadShowSlug :: Slug,
    -- | The text of the timeslot, if the show has one
    hadTimeslot :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via Payload HostAssignedData

-- | A show has no episode for a slot that comes soon.
data EpisodeMissingData = EpisodeMissingData
  { emdShowTitle :: Text,
    emdShowSlug :: Slug,
    emdShowDate :: Day,
    emdStartTime :: TimeOfDay
  }
  deriving stock (Eq, Show, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via Payload EpisodeMissingData

-- | A message from a staff member. This is the only kind with finished text.
data StaffMessageData = StaffMessageData
  { smdTitle :: Text,
    smdBody :: Text,
    smdSenderName :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving (Aeson.ToJSON, Aeson.FromJSON) via Payload StaffMessageData

-- | The JSON form of a payload record. A payload record derives its JSON
-- instances through this wrapper:
--
-- > deriving (Aeson.ToJSON, Aeson.FromJSON) via Payload HostAssignedData
--
-- A key is the field name with no prefix. The prefix is the lower case
-- letters before the first capital letter, and the capital letter becomes
-- lower case. For example, @hadShowTitle@ is @showTitle@.
newtype Payload a = Payload a

instance (Generic a, Aeson.GToJSON' Aeson.Value Aeson.Zero (Rep a)) => Aeson.ToJSON (Payload a) where
  toJSON :: Payload a -> Aeson.Value
  toJSON (Payload payload) = Aeson.genericToJSON payloadOptions payload

instance (Generic a, Aeson.GFromJSON Aeson.Zero (Rep a)) => Aeson.FromJSON (Payload a) where
  parseJSON :: Aeson.Value -> Aeson.Parser (Payload a)
  parseJSON = fmap Payload . Aeson.genericParseJSON payloadOptions

-- | The JSON options of every payload.
payloadOptions :: Aeson.Options
payloadOptions = Aeson.defaultOptions {Aeson.fieldLabelModifier = dropPrefix}
  where
    dropPrefix field = case dropWhile isLower field of
      first' : rest -> toLower first' : rest
      [] -> []

--------------------------------------------------------------------------------
-- Codec

-- | The JSON options of 'Notification'. The derived JSON of a notification is
-- @{"kind": "host_assigned", "payload": {...}}@. The database stores the two
-- fields in two columns.
notificationOptions :: Aeson.Options
notificationOptions =
  Aeson.defaultOptions
    { Aeson.sumEncoding = Aeson.TaggedObject "kind" "payload",
      Aeson.constructorTagModifier = Aeson.camelTo2 '_'
    }

-- | The kind text of a notification.
kindOf :: Notification -> Text
kindOf = fst . tagged

-- | The payload that the database stores.
encodePayload :: Notification -> Aeson.Value
encodePayload = snd . tagged

-- | Read a notification from a kind text and a payload, with the derived
-- parser.
decode :: Text -> Aeson.Value -> Either Text Notification
decode kind payload =
  first Text.pack $
    Aeson.parseEither (Aeson.genericParseJSON notificationOptions) $
      Aeson.object ["kind" .= kind, "payload" .= payload]

-- | The kind text and the payload of a notification. These are the two fields
-- of the derived JSON. The kind text comes from 'notificationOptions', as in
-- the derived parser.
tagged :: Notification -> (Text, Aeson.Value)
tagged = gtagged . from

-- | The kind text and the payload of a generic sum of constructors, each with
-- one field. A type of another shape has no instance, so the function is
-- total.
class GTagged f where
  gtagged :: f p -> (Text, Aeson.Value)

instance (GTagged f) => GTagged (D1 d f) where
  gtagged :: D1 d f p -> (Text, Aeson.Value)
  gtagged (M1 inner) = gtagged inner

instance (GTagged f, GTagged g) => GTagged (f :+: g) where
  gtagged :: (f :+: g) p -> (Text, Aeson.Value)
  gtagged = \case
    L1 left -> gtagged left
    R1 right -> gtagged right

instance (Constructor c, Aeson.ToJSON a) => GTagged (C1 c (S1 s (Rec0 a))) where
  gtagged :: C1 c (S1 s (Rec0 a)) p -> (Text, Aeson.Value)
  gtagged constructor@(M1 (M1 (K1 payload))) = (kind, Aeson.toJSON payload)
    where
      kind = Text.pack (Aeson.constructorTagModifier notificationOptions (conName constructor))

--------------------------------------------------------------------------------
-- Audience

-- | One part of an audience.
data Part
  = PartUser User.Id
  | PartRole UserRole
  | PartShowHosts Shows.Id
  deriving stock (Eq, Ord)

-- | The users who get a notification. The operation is union.
newtype Audience = Audience (Set Part)

instance Semigroup Audience where
  Audience left <> Audience right = Audience (Set.union left right)

-- | The audience of nobody.
instance Monoid Audience where
  mempty = Audience Set.empty

-- | One user.
toUser :: User.Id -> Audience
toUser = Audience . Set.singleton . PartUser

-- | A list of users.
toUsers :: [User.Id] -> Audience
toUsers = foldMap toUser

-- | The role and the roles above it.
toRole :: UserRole -> Audience
toRole role = Audience (Set.fromList (PartRole <$> [role .. maxBound]))

-- | The active hosts of one show.
toShowHosts :: Shows.Id -> Audience
toShowHosts = Audience . Set.singleton . PartShowHosts

-- | The three lists of 'Notifications.insert'.
parts :: Audience -> ([User.Id], [UserRole], [Shows.Id])
parts (Audience set) = (users, roles, showIds)
  where
    users = [userId | PartUser userId <- Set.toList set]
    roles = [role | PartRole role <- Set.toList set]
    showIds = [showId | PartShowHosts showId <- Set.toList set]

--------------------------------------------------------------------------------
-- Sending

-- | Write the event and the recipients. The result is the number of recipients.
deliver ::
  (MonadDB m) =>
  Audience ->
  Notification ->
  m (Either UsageError Int64)
deliver audience notification =
  execStatement $
    Notifications.insert
      (kindOf notification)
      (encodePayload notification)
      users
      roles
      showIds
  where
    (users, roles, showIds) = parts audience

-- | 'deliver', with a database failure logged and dropped.
notify ::
  (MonadDB m, Log.MonadLog m) =>
  Audience ->
  Notification ->
  m ()
notify audience notification =
  deliver audience notification >>= \case
    Right _ -> pure ()
    Left err ->
      Log.logAttention "Failed to create notification" $
        Aeson.object
          [ "kind" .= kindOf notification,
            "error" .= show err
          ]

--------------------------------------------------------------------------------
-- Reading

-- | A notification of one user, with the state of the user.
data Item = Item
  { itemId :: Notifications.Id,
    itemNotification :: Notification,
    itemCreatedAt :: UTCTime,
    itemReadAt :: Maybe UTCTime
  }
  deriving stock (Eq, Show)

-- | Decode rows. A row that does not decode is logged and left out.
decodeRows :: (Log.MonadLog m) => [Notifications.Model] -> m [Item]
decodeRows models = catMaybes <$> traverse decodeRow models

decodeRow :: (Log.MonadLog m) => Notifications.Model -> m (Maybe Item)
decodeRow model =
  case decode (Notifications.mKind model) (Notifications.mPayload model) of
    Right notification ->
      pure $
        Just
          Item
            { itemId = Notifications.mId model,
              itemNotification = notification,
              itemCreatedAt = Notifications.mCreatedAt model,
              itemReadAt = Notifications.mReadAt model
            }
    Left err -> do
      Log.logAttention "Failed to decode notification" $
        Aeson.object
          [ "id" .= Notifications.unId (Notifications.mId model),
            "kind" .= Notifications.mKind model,
            "error" .= err
          ]
      pure Nothing
