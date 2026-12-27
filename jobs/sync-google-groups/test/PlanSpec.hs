module PlanSpec (spec) where

--------------------------------------------------------------------------------

import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Domain.Types.EmailAddress (EmailAddress, mkEmailAddress)
import GoogleGroups (GroupMember (..), GroupMemberRole (..), MemberId (..), MemberRef (..), Role (..), roleText, settableRole)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Sync
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

--------------------------------------------------------------------------------

-- | A valid email address for a test.
email :: Text -> EmailAddress
email t = fromRight (error ("Invalid test email: " <> Text.unpack t)) (mkEmailAddress t)

-- | Build a GroupMember with the given email and role. Type and status do not
-- affect the plan, so they are fixed. The id comes from the email.
memberOf :: EmailAddress -> GroupMemberRole -> GroupMember
memberOf address role =
  GroupMember
    { gmId = idOf address,
      gmEmail = address,
      gmRole = role,
      gmType = "USER",
      gmStatus = "ACTIVE"
    }

-- | 'memberOf', from the text of the email.
member :: Text -> GroupMemberRole -> GroupMember
member = memberOf . email

-- | The id that 'memberOf' gives to an email.
idOf :: EmailAddress -> MemberId
idOf address = MemberId ("id-" <> display address)

-- | The reference that the plan has for a member that 'member' built.
ref :: Text -> MemberRef
ref t = MemberRef (idOf (email t)) (email t)

spec :: Spec
spec = do
  describe "computePlan" $ do
    it "adds a missing staff email to the Hosts group as MANAGER" $
      computePlan hostsGroupManaged (hostsGroupDesired (set ["jo@kpbj.fm"]) (set [])) []
        `shouldBe` Plan [(email "jo@kpbj.fm", Manager)] [] [] []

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
        `shouldBe` Plan [] [] [] [email "o@kpbj.fm", email "x@kpbj.fm"]

    it "skips a non-staff MANAGER and removes a non-staff MEMBER in the Staff group" $
      computePlan staffGroupManaged (staffGroupDesired (set [])) [member "boss@kpbj.fm" RoleManager, member "gone@kpbj.fm" RoleMember]
        `shouldBe` Plan [] [] [ref "gone@kpbj.fm"] [email "boss@kpbj.fm"]

    it "keeps a staff MANAGER of the Staff group as MANAGER" $
      computePlan staffGroupManaged (staffGroupDesired (set ["boss@kpbj.fm"])) [member "boss@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [] [] []

    it "matches a mixed-case member to a mixed-case staff email" $
      computePlan hostsGroupManaged (hostsGroupDesired (set ["Jo@KPBJ.fm"]) (set [])) [member "JO@kpbj.fm" RoleManager]
        `shouldBe` Plan [] [] [] []

    it "gives a role change and a removal the id from the member list" $
      computePlan
        hostsGroupManaged
        (hostsGroupDesired (set ["dj@example.org"]) (set []))
        [ GroupMember (MemberId "102") (email "DJ@example.org") RoleMember "USER" "UNKNOWN",
          GroupMember (MemberId "103") (email "ex@example.org") RoleMember "USER" "ACTIVE"
        ]
        `shouldBe` Plan
          []
          [(MemberRef (MemberId "102") (email "dj@example.org"), Manager)]
          [MemberRef (MemberId "103") (email "ex@example.org")]
          []

    it "brings every managed member to its desired role and keeps the others" $ hedgehog $ do
      managed <- forAll genManaged
      desired <- forAll genDesired
      current <- forAll genMembers
      let plan = computePlan managed desired current
          result = apply plan current
          isManaged r = maybe False (`Set.member` managed) (settableRole r)
      for_ current $ \m -> do
        let e = gmEmail m
        if isManaged (gmRole m)
          then Map.lookup e result === fmap toGroupRole (Map.lookup e desired)
          else Map.lookup e result === Just (gmRole m)
      for_ (Map.toList (Map.difference desired (roles current))) $ \(e, d) ->
        Map.lookup e result === Just (toGroupRole d)
      let replan = computePlan managed desired (map (uncurry memberOf) (Map.toList result))
      (planAdd replan, planChangeRole replan, planRemove replan) === ([], [], [])

  describe "validEmails" $ do
    it "gives the same address for each case of an email" $
      validEmails ["Jo@KPBJ.fm", "jo@kpbj.fm"] `shouldBe` ([], set ["jo@kpbj.fm"])

    it "gives back the text of each value that is not an email" $
      validEmails ["jo@kpbj.fm", "not an email", ""] `shouldBe` (["not an email", ""], set ["jo@kpbj.fm"])

  describe "hostsGroupDesired" $
    it "gives MANAGER to an email that is staff and host" $
      hostsGroupDesired (set ["dj@kpbj.fm"]) (set ["dj@kpbj.fm"]) `shouldBe` Map.fromList [(email "dj@kpbj.fm", Manager)]

  describe "roles" $ do
    it "renders each settable role as the API name" $
      map roleText [minBound .. maxBound] `shouldBe` ["MEMBER", "MANAGER"]

    it "has no settable role for an OWNER" $
      settableRole RoleOwner `shouldBe` Nothing

set :: [Text] -> Set EmailAddress
set = Set.fromList . map email

--------------------------------------------------------------------------------
-- Property helpers

pool :: [EmailAddress]
pool = map email ["a@kpbj.fm", "b@kpbj.fm", "c@kpbj.fm", "d@example.org", "e@example.org", "f@example.org"]

genManaged :: Gen (Set Role)
genManaged = Set.fromList <$> Gen.subsequence [Member, Manager]

genDesired :: Gen (Map EmailAddress Role)
genDesired = do
  emails <- Gen.subsequence pool
  Map.fromList <$> traverse (\e -> (,) e <$> Gen.element [Member, Manager]) emails

genMembers :: Gen [GroupMember]
genMembers = do
  emails <- Gen.subsequence pool
  traverse genMember emails
  where
    genMember e = memberOf e <$> Gen.element [RoleOwner, RoleManager, RoleMember, RoleUnknown "X"]

toGroupRole :: Role -> GroupMemberRole
toGroupRole = \case
  Member -> RoleMember
  Manager -> RoleManager

-- | The role of each member, keyed by email.
roles :: [GroupMember] -> Map EmailAddress GroupMemberRole
roles = Map.fromList . map (\m -> (gmEmail m, gmRole m))

-- | The membership after the plan runs, keyed by email.
apply :: Plan -> [GroupMember] -> Map EmailAddress GroupMemberRole
apply plan current =
  let afterRemove = foldr (Map.delete . mrEmail) (roles current) (planRemove plan)
      afterChange = foldr (\(m, r) -> Map.insert (mrEmail m) (toGroupRole r)) afterRemove (planChangeRole plan)
   in foldr (\(e, r) -> Map.insert e (toGroupRole r)) afterChange (planAdd plan)
