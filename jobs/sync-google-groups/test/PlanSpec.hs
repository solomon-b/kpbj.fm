module PlanSpec (spec) where

--------------------------------------------------------------------------------

import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GoogleGroups (GroupMember (..), GroupMemberRole (..), MemberId (..), MemberRef (..), Role (..), roleText, settableRole)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Sync
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

-- | Build a GroupMember with the given email and role. Type and status do not
-- affect the plan, so they are fixed. The id comes from the email.
member :: Text -> GroupMemberRole -> GroupMember
member email role =
  GroupMember
    { gmId = idOf email,
      gmEmail = email,
      gmRole = role,
      gmType = "USER",
      gmStatus = "ACTIVE"
    }

-- | The id that 'member' gives to an email. It ignores case, as the group
-- does.
idOf :: Text -> MemberId
idOf email = MemberId ("id-" <> Text.toLower email)

-- | The reference that the plan has for a member that 'member' built.
ref :: Text -> MemberRef
ref email = MemberRef (idOf email) email

spec :: Spec
spec = do
  describe "computePlan" $ do
    it "adds a missing staff email to the Hosts group as MANAGER" $
      computePlan hostsGroupManaged (hostsGroupDesired (set ["jo@kpbj.fm"]) (set [])) []
        `shouldBe` Plan [("jo@kpbj.fm", Manager)] [] [] []

    it "promotes a host MEMBER who becomes staff" $
      computePlan hostsGroupManaged (hostsGroupDesired (set ["dj@kpbj.fm"]) (set ["dj@kpbj.fm"])) [member "dj@kpbj.fm" RoleMember]
        `shouldBe` Plan [] [(ref "dj@kpbj.fm", Manager)] [] []

    it "demotes a MANAGER who left staff but is still a host" $
      computePlan hostsGroupManaged (hostsGroupDesired (set []) (set ["ex@kpbj.fm"])) [member "ex@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [(ref "ex@kpbj.fm", Member)] [] []

    it "removes a MANAGER who left staff and is not a host" $
      computePlan hostsGroupManaged (hostsGroupDesired (set []) (set [])) [member "ex@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [] [ref "ex@kpbj.fm"] []

    it "never changes an OWNER or an unknown role" $
      computePlan hostsGroupManaged Map.empty [member "o@kpbj.fm" RoleOwner, member "x@kpbj.fm" (RoleUnknown "X")]
        `shouldBe` Plan [] [] [] ["o@kpbj.fm", "x@kpbj.fm"]

    it "skips a non-staff MANAGER and removes a non-staff MEMBER in the Staff group" $
      computePlan staffGroupManaged (staffGroupDesired (set [])) [member "boss@kpbj.fm" RoleManager, member "gone@kpbj.fm" RoleMember]
        `shouldBe` Plan [] [] [ref "gone@kpbj.fm"] ["boss@kpbj.fm"]

    it "keeps a staff MANAGER of the Staff group as MANAGER" $
      computePlan staffGroupManaged (staffGroupDesired (set ["boss@kpbj.fm"])) [member "boss@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [] [] []

    it "matches a mixed-case member to a mixed-case staff email" $
      computePlan hostsGroupManaged (hostsGroupDesired (normalizeEmails ["Jo@KPBJ.fm"]) (set [])) [member "JO@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [] [] []

    it "gives a role change and a removal the id from the member list" $
      computePlan
        hostsGroupManaged
        (hostsGroupDesired (set ["dj@example.org"]) (set []))
        [ GroupMember (MemberId "102") "DJ@example.org" RoleMember "USER" "UNKNOWN",
          GroupMember (MemberId "103") "ex@example.org" RoleMember "USER" "ACTIVE"
        ]
        `shouldBe` Plan
          []
          [(MemberRef (MemberId "102") "dj@example.org", Manager)]
          [MemberRef (MemberId "103") "ex@example.org"]
          []

    it "brings every managed member to its desired role and keeps the others" $ hedgehog $ do
      managed <- forAll genManaged
      desired <- forAll genDesired
      current <- forAll genMembers
      let plan = computePlan managed desired current
          result = apply plan current
          isManaged r = maybe False (`Set.member` managed) (settableRole r)
      for_ current $ \m -> do
        let e = Text.toLower (gmEmail m)
        if isManaged (gmRole m)
          then Map.lookup e result === fmap toGroupRole (Map.lookup e desired)
          else Map.lookup e result === Just (gmRole m)
      for_ (Map.toList (Map.difference desired (lowered current))) $ \(e, d) ->
        Map.lookup e result === Just (toGroupRole d)
      let replan = computePlan managed desired (map (uncurry member) (Map.toList result))
      (planAdd replan, planChangeRole replan, planRemove replan) === ([], [], [])

  describe "hostsGroupDesired" $
    it "gives MANAGER to an email that is staff and host" $
      hostsGroupDesired (set ["dj@kpbj.fm"]) (set ["dj@kpbj.fm"]) `shouldBe` Map.fromList [("dj@kpbj.fm", Manager)]

  describe "roles" $ do
    it "renders each settable role as the API name" $
      map roleText [minBound .. maxBound] `shouldBe` ["MEMBER", "MANAGER"]

    it "has no settable role for an OWNER" $
      settableRole RoleOwner `shouldBe` Nothing

set :: [Text] -> Set Text
set = Set.fromList

--------------------------------------------------------------------------------
-- Property helpers

pool :: [Text]
pool = ["a@x", "b@x", "c@x", "d@x", "e@x", "f@x"]

genManaged :: Gen (Set Role)
genManaged = Set.fromList <$> Gen.subsequence [Member, Manager]

genDesired :: Gen (Map Text Role)
genDesired = do
  emails <- Gen.subsequence pool
  Map.fromList <$> traverse (\e -> (,) e <$> Gen.element [Member, Manager]) emails

genMembers :: Gen [GroupMember]
genMembers = do
  emails <- Gen.subsequence pool
  traverse genMember emails
  where
    genMember e = do
      shown <- Gen.element [e, Text.toUpper e]
      role <- Gen.element [RoleOwner, RoleManager, RoleMember, RoleUnknown "X"]
      pure (member shown role)

toGroupRole :: Role -> GroupMemberRole
toGroupRole = \case
  Member -> RoleMember
  Manager -> RoleManager

lowered :: [GroupMember] -> Map Text GroupMemberRole
lowered = Map.fromList . map (\m -> (Text.toLower (gmEmail m), gmRole m))

-- | The membership after the plan runs, keyed by lowercase email.
apply :: Plan -> [GroupMember] -> Map Text GroupMemberRole
apply plan current =
  let afterRemove = foldr (Map.delete . mrEmail) (lowered current) (planRemove plan)
      afterChange = foldr (\(m, r) -> Map.insert (mrEmail m) (toGroupRole r)) afterRemove (planChangeRole plan)
   in foldr (\(e, r) -> Map.insert e (toGroupRole r)) afterChange (planAdd plan)
