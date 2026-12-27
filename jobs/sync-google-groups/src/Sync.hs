module Sync
  ( -- * Plan
    Plan (..),
    computePlan,
    normalizeEmails,

    -- * Groups
    staffGroupDesired,
    staffGroupManaged,
    hostsGroupDesired,
    hostsGroupManaged,
  )
where

--------------------------------------------------------------------------------

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GoogleGroups (GroupMember (..), MemberRef (..), Role (..), settableRole)

--------------------------------------------------------------------------------
-- Plan

-- | The changes that make a group match its desired members. Each list is
-- sorted by email, and each email is in lowercase.
data Plan = Plan
  { -- | Emails to add, with their roles.
    planAdd :: [(Text, Role)],
    -- | Members whose role changes, with their new roles.
    planChangeRole :: [(MemberRef, Role)],
    -- | Members to remove.
    planRemove :: [MemberRef],
    -- | Members with a role that the sync does not manage, and that are not
    -- desired. The sync reports them and leaves them alone.
    planSkipped :: [Text]
  }
  deriving stock (Show, Eq)

-- | Compute the plan for one group.
--
-- The sync changes a member only if its role is in the managed set. A
-- managed member that is desired gets its desired role. A managed member
-- that is not desired is removed. A desired email with no member is added.
computePlan ::
  -- | The roles that the sync manages in this group
  Set Role ->
  -- | The desired role of each email, keyed by lowercase email
  Map Text Role ->
  -- | The current members of the group
  [GroupMember] ->
  Plan
computePlan managed desired current =
  Plan
    { planAdd = Map.toAscList (Map.difference desired currentMembers),
      planChangeRole =
        [ (ref e m, d)
        | (e, m) <- Map.toAscList currentMembers,
          isManaged m,
          Just d <- [Map.lookup e desired],
          settableRole (gmRole m) /= Just d
        ],
      planRemove =
        [ref e m | (e, m) <- Map.toAscList currentMembers, isManaged m, Map.notMember e desired],
      planSkipped =
        [e | (e, m) <- Map.toAscList currentMembers, not (isManaged m), Map.notMember e desired]
    }
  where
    currentMembers = Map.fromList [(Text.toLower (gmEmail m), m) | m <- current]
    isManaged m = maybe False (`Set.member` managed) (settableRole (gmRole m))
    ref e m = MemberRef {mrId = gmId m, mrEmail = e}

-- | Lowercase each email and remove duplicates.
normalizeEmails :: [Text] -> Set Text
normalizeEmails = Set.fromList . map Text.toLower

--------------------------------------------------------------------------------
-- Groups

-- | Every staff email is a MEMBER of the Staff group.
staffGroupDesired ::
  -- | Staff emails, in lowercase
  Set Text ->
  Map Text Role
staffGroupDesired = Map.fromSet (const Member)

-- | The sync manages only MEMBERs of the Staff group. Its MANAGERs and
-- OWNERs are set by hand.
staffGroupManaged :: Set Role
staffGroupManaged = Set.fromList [Member]

-- | Staff are MANAGERs and hosts are MEMBERs of the Hosts group. An email in
-- both sets is a MANAGER.
hostsGroupDesired ::
  -- | Staff emails, in lowercase
  Set Text ->
  -- | Host emails, in lowercase
  Set Text ->
  Map Text Role
hostsGroupDesired staff hosts =
  Map.unionWith max (Map.fromSet (const Manager) staff) (Map.fromSet (const Member) hosts)

-- | The sync manages MEMBERs and MANAGERs of the Hosts group. Its OWNERs are
-- set by hand.
hostsGroupManaged :: Set Role
hostsGroupManaged = Set.fromList [Member, Manager]
