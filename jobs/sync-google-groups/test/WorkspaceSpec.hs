module WorkspaceSpec (spec) where

--------------------------------------------------------------------------------

import Data.Aeson qualified as Aeson
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Test.Hspec
import Workspace (WorkspaceUser (..), activeEmails, parseUsersResponse)

--------------------------------------------------------------------------------

-- | Parse a users response from JSON text.
parse :: ByteString -> Maybe ([WorkspaceUser], Maybe Text)
parse body = Aeson.decode body >>= parseMaybe parseUsersResponse

page :: ByteString
page =
  "{\"users\":[\
  \{\"primaryEmail\":\"a@kpbj.fm\",\"suspended\":false,\"archived\":false},\
  \{\"primaryEmail\":\"b@kpbj.fm\",\"suspended\":true,\"archived\":false},\
  \{\"primaryEmail\":\"c@kpbj.fm\",\"suspended\":false,\"archived\":true},\
  \{\"primaryEmail\":\"d@kpbj.fm\"}],\
  \\"nextPageToken\":\"t2\"}"

users :: [WorkspaceUser]
users =
  [ WorkspaceUser "a@kpbj.fm" False False,
    WorkspaceUser "b@kpbj.fm" True False,
    WorkspaceUser "c@kpbj.fm" False True,
    WorkspaceUser "d@kpbj.fm" False False
  ]

spec :: Spec
spec = do
  describe "parseUsersResponse" $ do
    it "reads each user and the next page token" $
      parse page `shouldBe` Just (users, Just "t2")

    it "reads a response with no users key as an empty page" $
      parse "{\"kind\":\"admin#directory#users\"}" `shouldBe` Just ([], Nothing)

  describe "activeEmails" $
    it "drops suspended and archived users" $
      activeEmails users `shouldBe` ["a@kpbj.fm", "d@kpbj.fm"]
