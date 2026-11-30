-- | Render tests for the host select of the show forms.
module Component.Form.HostSelectSpec (spec) where

--------------------------------------------------------------------------------

import Component.Form.HostSelect (hostSelect)
import Component.Input qualified as Input
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Lazy qualified as Lazy
import Design.Tokens qualified as Tokens
import Domain.Types.DisplayName (mkDisplayNameUnsafe)
import Domain.Types.FullName (mkFullNameUnsafe)
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Test.Gen.EmailAddress (mkEmailAddressUnsafe)
import Test.Hspec
import Test.Samples (sampleTime)

--------------------------------------------------------------------------------

spec :: Spec
spec = describe "Component.Form.HostSelect" $ do
  let ada = host 1 "Ada"
      bea = host 2 "Bea"
      html = render (hostSelect [ada, bea] (Set.singleton (User.Id 2)))

  it "draws the search field with the shared input" $
    html `shouldSatisfy` Lazy.isInfixOf (Lazy.dropEnd 1 (render (Input.input [])))

  it "has no inverse header bar" $
    html `shouldNotSatisfy` Lazy.isInfixOf (Lazy.fromStrict Tokens.bgInverse)

  it "gives the number of hosts as plain text" $
    html `shouldSatisfy` Lazy.isInfixOf "2 hosts available"

  it "checks only the box of a current host" $ do
    Lazy.count " checked" html `shouldBe` 1
    html `shouldSatisfy` Lazy.isInfixOf "Current host"

  it "puts the current hosts first" $
    fst (Lazy.breakOn "Bea" html) `shouldNotSatisfy` Lazy.isInfixOf "Ada"

  it "checks no box for a new show" $
    render (hostSelect [ada, bea] Set.empty) `shouldNotSatisfy` Lazy.isInfixOf " checked"

--------------------------------------------------------------------------------

render :: Lucid.Html () -> Lazy.Text
render = Lucid.renderText

-- | A host with the given user id and display name.
host :: Int -> Text -> UserMetadata.UserWithMetadata
host n name =
  UserMetadata.UserWithMetadata
    { UserMetadata.uwmUserId = User.Id (fromIntegral n),
      UserMetadata.uwmEmail = mkEmailAddressUnsafe (name <> "@example.com"),
      UserMetadata.uwmUserCreatedAt = sampleTime,
      UserMetadata.uwmUserUpdatedAt = sampleTime,
      UserMetadata.uwmSuspendedAt = Nothing,
      UserMetadata.uwmSuspensionReason = Nothing,
      UserMetadata.uwmMetadataId = UserMetadata.Id (fromIntegral n),
      UserMetadata.uwmUserMetadataUserId = User.Id (fromIntegral n),
      UserMetadata.uwmDisplayName = mkDisplayNameUnsafe name,
      UserMetadata.uwmFullName = mkFullNameUnsafe name,
      UserMetadata.uwmAvatarUrl = Nothing,
      UserMetadata.uwmUserRole = UserMetadata.Host
    }
