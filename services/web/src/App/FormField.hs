-- | Parsers for form fields.
--
-- A form decoder calls these, so the handler receives a typed value and does
-- no parse of its own. The 'Left' text is for the user. "App.ErrorFormatters"
-- shows it in a banner.
module App.FormField
  ( emailField,
    checkboxField,
  )
where

--------------------------------------------------------------------------------

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Domain.Types.EmailAddress (EmailAddress, mkEmailAddress)

--------------------------------------------------------------------------------

-- | Parse the text of an email field.
--
-- Spaces around the address are removed first. A user often pastes them.
emailField :: Text -> Either Text EmailAddress
emailField =
  first (const "Please enter a valid email address.")
    . mkEmailAddress
    . Text.strip

-- | Read a checkbox field. The result is 'True' when the box is checked.
--
-- A browser sends the value @on@ for a checked box, and no field for a box
-- that is not checked. Each other value, such as @false@ or an empty value,
-- is not a checked box.
checkboxField ::
  -- | The value of the field, or 'Nothing' for a form with no such field
  Maybe Text ->
  Bool
checkboxField = (== Just "on")
