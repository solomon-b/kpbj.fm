module GoogleGroupsSpec (spec) where

--------------------------------------------------------------------------------

import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import GoogleGroups (GroupMember (..), GroupMemberRole (..), MemberId (..), memberUrl, parseMembersResponse)
import Test.Hspec

--------------------------------------------------------------------------------

-- | Parse a members response from JSON text.
parse :: ByteString -> Maybe ([GroupMember], Maybe Text)
parse body = Aeson.decode body >>= parseMaybe parseMembersResponse

-- | The second member has no @status@. The Directory API leaves it out for a
-- member that it cannot resolve to an account by email.
page :: ByteString
page =
  "{\"members\":[\
  \{\"id\":\"101\",\"email\":\"jo@kpbj.fm\",\"role\":\"MANAGER\",\"type\":\"USER\",\"status\":\"ACTIVE\"},\
  \{\"id\":\"102\",\"email\":\"dj@example.org\",\"role\":\"MEMBER\",\"type\":\"USER\"}],\
  \\"nextPageToken\":\"t2\"}"

members :: [GroupMember]
members =
  [ GroupMember (MemberId "101") "jo@kpbj.fm" RoleManager "USER" "ACTIVE",
    GroupMember (MemberId "102") "dj@example.org" RoleMember "USER" "UNKNOWN"
  ]

spec :: Spec
spec = do
  describe "parseMembersResponse" $ do
    it "reads the id of each member and the next page token" $
      parse page `shouldBe` Just (members, Just "t2")

    it "reads a response with no members key as an empty page" $
      parse "{\"kind\":\"admin#directory#members\"}" `shouldBe` Just ([], Nothing)

    it "rejects a member with no id" $
      parse "{\"members\":[{\"email\":\"jo@kpbj.fm\",\"role\":\"MEMBER\",\"type\":\"USER\"}]}" `shouldBe` Nothing

  describe "memberUrl" $
    it "addresses a member by its id" $
      memberUrl "hosts@kpbj.fm" (MemberId "102")
        `shouldBe` "https://admin.googleapis.com/admin/directory/v1/groups/hosts@kpbj.fm/members/102"
