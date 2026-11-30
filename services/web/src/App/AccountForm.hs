-- | The checks that the forms for a new account or a new password share.
--
-- The browser requires each field, but it does not compare the two entries of
-- the password. A request can also come from a script and not from the form.
-- So the server makes these checks.
module App.AccountForm
  ( -- * Password
    PasswordError (..),
    NewPassword,
    checkNewPassword,
    hashNewPassword,

    -- * Terms
    termsNotAccepted,
  )
where

--------------------------------------------------------------------------------

import Control.Monad.IO.Class (MonadIO)
import Data.Foldable (fold)
import Data.List (intersperse)
import Data.Password.Argon2 (Argon2, Password, PasswordHash, hashPassword, unsafeShowPassword)
import Data.Password.Validate qualified as PW.Validate
import Data.Text (Text)
import Data.Text.Display (Display (..))
import OrphanInstances.Password ()

--------------------------------------------------------------------------------

-- | Why a new password is refused.
data PasswordError
  = -- | The password does not meet the password policy.
    InvalidPassword [PW.Validate.InvalidReason]
  | -- | The confirmation is not the same as the password.
    PasswordMismatch
  deriving stock (Show)

instance Display PasswordError where
  displayBuilder = \case
    InvalidPassword reasons ->
      "Password is invalid: " <> fold (intersperse " " (map displayBuilder reasons))
    PasswordMismatch -> "Passwords do not match."

-- | A password that meets the policy and is the same as its confirmation.
--
-- Only 'checkNewPassword' makes one.
newtype NewPassword = NewPassword Password

-- | Check a new password against the policy and against its confirmation.
--
-- The check compares the two plain values and does no hash, so a refusal is
-- cheap. One visitor sends the two values, so the time of the comparison
-- shows that visitor nothing new.
checkNewPassword ::
  -- | The password
  Password ->
  -- | The confirmation
  Password ->
  Either PasswordError NewPassword
checkNewPassword password confirmation =
  case PW.Validate.validatePassword PW.Validate.defaultPasswordPolicy_ password of
    PW.Validate.InvalidPassword reasons -> Left (InvalidPassword reasons)
    PW.Validate.ValidPassword
      | unsafeShowPassword password == unsafeShowPassword confirmation -> Right (NewPassword password)
      | otherwise -> Left PasswordMismatch

-- | Hash a password that passed 'checkNewPassword'.
hashNewPassword :: (MonadIO m) => NewPassword -> m (PasswordHash Argon2)
hashNewPassword (NewPassword password) = hashPassword password

--------------------------------------------------------------------------------

-- | The text for a form that came with no agreement to the terms.
termsNotAccepted :: Text
termsNotAccepted = "You must agree to the Terms of Service and the Privacy Policy."
