module GoogleGroupsSpec (spec) where

--------------------------------------------------------------------------------

import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Either (fromRight)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.EmailAddress (EmailAddress, mkEmailAddress)
import GoogleGroups (GroupMember (..), GroupMemberRole (..), MemberId (..), memberUrl, parseMembersResponse)
import Test.Hspec

--------------------------------------------------------------------------------

-- | Parse a members response from JSON text.
parse :: ByteString -> Maybe ([Either Text GroupMember], Maybe Text)
parse body = Aeson.decode body >>= parseMaybe parseMembersResponse

-- | A valid email address for a test.
email :: Text -> EmailAddress
email t = fromRight (error ("Invalid test email: " <> Text.unpack t)) (mkEmailAddress t)

-- | The second member has no @status@. The Directory API leaves it out for a
-- member that it cannot resolve to an account by email. The third member has
-- an email that is not valid.
page :: ByteString
page =
  "{\"members\":[\
  \{\"id\":\"101\",\"email\":\"Jo@kpbj.fm\",\"role\":\"MANAGER\",\"type\":\"USER\",\"status\":\"ACTIVE\"},\
  \{\"id\":\"102\",\"email\":\"dj@example.org\",\"role\":\"MEMBER\",\"type\":\"USER\"},\
  \{\"id\":\"103\",\"email\":\"not an email\",\"role\":\"MEMBER\",\"type\":\"USER\"}],\
  \\"nextPageToken\":\"t2\"}"

members :: [Either Text GroupMember]
members =
  [ Right (GroupMember (MemberId "101") (email "jo@kpbj.fm") RoleManager "USER" "ACTIVE"),
    Right (GroupMember (MemberId "102") (email "dj@example.org") RoleMember "USER" "UNKNOWN"),
    Left "not an email"
  ]

spec :: Spec
spec = do
  describe "parseMembersResponse" $ do
    it "reads each member, the text of an invalid email, and the next page token" $
      parse page `shouldBe` Just (members, Just "t2")

    it "reads a response with no members key as an empty page" $
      parse "{\"kind\":\"admin#directory#members\"}" `shouldBe` Just ([], Nothing)

    it "rejects a member with no id" $
      parse "{\"members\":[{\"email\":\"jo@kpbj.fm\",\"role\":\"MEMBER\",\"type\":\"USER\"}]}" `shouldBe` Nothing

  describe "memberUrl" $
    it "addresses a member by its id" $
      memberUrl "hosts@kpbj.fm" (MemberId "102")
        `shouldBe` "https://admin.googleapis.com/admin/directory/v1/groups/hosts@kpbj.fm/members/102"
