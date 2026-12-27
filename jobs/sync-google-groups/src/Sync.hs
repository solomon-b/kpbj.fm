module Sync
  ( -- * Plan
    Plan (..),
    computePlan,
    validEmails,

    -- * Groups
    staffGroupDesired,
    staffGroupManaged,
    hostsGroupDesired,
    hostsGroupManaged,
  )
where

--------------------------------------------------------------------------------

import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Domain.Types.EmailAddress (EmailAddress, mkEmailAddress)
import GoogleGroups (GroupMember (..), MemberRef (..), Role (..), settableRole)

--------------------------------------------------------------------------------
-- Plan

-- | The changes that make a group match its desired members. Each list is
-- sorted by email.
data Plan = Plan
  { -- | Emails to add, with their roles.
    planAdd :: [(EmailAddress, Role)],
    -- | Members whose role changes, with their new roles.
    planChangeRole :: [(MemberRef, Role)],
    -- | Members to remove.
    planRemove :: [MemberRef],
    -- | Members with a role that the sync does not manage, and that are not
    -- desired. The sync reports them and leaves them alone.
    planSkipped :: [EmailAddress]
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
  -- | The desired role of each email
  Map EmailAddress Role ->
  -- | The current members of the group
  [GroupMember] ->
  Plan
computePlan managed desired current =
  Plan
    { planAdd = Map.toAscList (Map.difference desired currentMembers),
      planChangeRole =
        [ (ref m, d)
        | (e, m) <- Map.toAscList currentMembers,
          isManaged m,
          Just d <- [Map.lookup e desired],
          settableRole (gmRole m) /= Just d
        ],
      planRemove =
        [ref m | (e, m) <- Map.toAscList currentMembers, isManaged m, Map.notMember e desired],
      planSkipped =
        [e | (e, m) <- Map.toAscList currentMembers, not (isManaged m), Map.notMember e desired]
    }
  where
    currentMembers = Map.fromList [(gmEmail m, m) | m <- current]
    isManaged m = maybe False (`Set.member` managed) (settableRole (gmRole m))
    ref m = MemberRef {mrId = gmId m, mrEmail = gmEmail m}

-- | Split the text of emails into the values that are not valid emails and
-- the set of the valid addresses. An 'EmailAddress' is in lowercase, so two
-- values that differ only in case give one address.
validEmails :: [Text] -> ([Text], Set EmailAddress)
validEmails = fmap Set.fromList . partitionEithers . map (\t -> first (const t) (mkEmailAddress t))

--------------------------------------------------------------------------------
-- Groups

-- | Every staff email is a MEMBER of the Staff group.
staffGroupDesired ::
  -- | Staff emails
  Set EmailAddress ->
  Map EmailAddress Role
staffGroupDesired = Map.fromSet (const Member)

-- | The sync manages only MEMBERs of the Staff group. Its MANAGERs and
-- OWNERs are set by hand.
staffGroupManaged :: Set Role
staffGroupManaged = Set.fromList [Member]

-- | Staff are MANAGERs and hosts are MEMBERs of the Hosts group. An email in
-- both sets is a MANAGER.
hostsGroupDesired ::
  -- | Staff emails
  Set EmailAddress ->
  -- | Host emails
  Set EmailAddress ->
  Map EmailAddress Role
hostsGroupDesired staff hosts =
  Map.unionWith max (Map.fromSet (const Manager) staff) (Map.fromSet (const Member) hosts)

-- | The sync manages MEMBERs and MANAGERs of the Hosts group. Its OWNERs are
-- set by hand.
hostsGroupManaged :: Set Role
hostsGroupManaged = Set.fromList [Member, Manager]
