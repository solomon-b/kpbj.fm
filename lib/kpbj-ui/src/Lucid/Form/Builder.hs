-- | Form Builder: Writer Monad-Based Form Builder with Semantic CSS Classes
--
-- This module provides a declarative API for building forms using @do@ notation.
-- The renderer outputs semantic CSS classes (fb-*) that can be styled by the
-- consuming application.
--
-- = Example Usage
--
-- > import Lucid.Form.Builder
-- >
-- > myForm :: Lucid.Html ()
-- > myForm = renderForm config formBuilder
-- >   where
-- >     config = defaultFormConfig
-- >       { fcAction = "/submit"
-- >       , fcHtmxTarget = Just "#main-content"
-- >       }
-- >
-- >     formBuilder = do
-- >       hidden "csrf_token" token
-- >
-- >       section "User Details" do
-- >         textField "name" do
-- >           label "Full Name"
-- >           placeholder "Enter your name"
-- >           required
-- >           minLength 2
-- >
-- >         textField "email" do
-- >           label "Email Address"
-- >           required
-- >           pattern "[^@]+@[^@]+"
-- >
-- >       section "Profile" do
-- >         textareaField "bio" 4 do
-- >           label "Biography"
-- >           maxLength 500
-- >           hint "Tell us about yourself"
-- >
-- >         fileField "avatar" (Just "image/*") do
-- >           label "Profile Picture"
-- >           maxSize 5
--
-- = Styles
--
-- The buttons and the basic inputs (text, textarea, select, checkbox, radio,
-- labels, hints, and error messages) render through the "Component" modules
-- with Tailwind classes.
--
-- The other parts have semantic classes with the @fb-@ prefix:
--
-- * Form structure: @fb-form@, @fb-title@, @fb-section@, @fb-footer@
-- * File pickers: @fb-file-zone@, @fb-image-zone@, @fb-audio-container@
-- * Toggles: @fb-toggle@, @fb-toggle--checked@
--
-- "Design.FormStyles" gives the CSS rules for these classes.
module Lucid.Form.Builder
  ( -- * Form Building
    FormBuilder,
    renderForm,

    -- * Form Configuration
    FormConfig (..),
    FooterLook (..),
    SectionLook (..),
    defaultFormConfig,

    -- * Field Functions
    textField,
    urlField,
    passwordField,
    textareaField,
    selectField,
    radioField,
    tilesField,
    fileField,
    imageField,
    imagesField,
    audioField,
    stagedImageField,
    stagedAudioField,
    dateTimeField,
    dateField,
    numberField,
    checkboxField,
    toggleField,

    -- * Hidden Fields
    hidden,

    -- * Form Metadata
    formTitle,
    formSubtitle,

    -- * Structure
    section,
    conditional,
    plain,

    -- * Footer Items (Buttons and Inline Controls)
    submitButton,
    cancelButton,
    footerToggle,
    footerContent,
    footerHint,

    -- * Field Configuration
    FieldBuilder,
    label,
    placeholder,
    hint,
    description,
    value,
    disabled,

    -- * File Field Configuration
    maxSize,
    buttonText,
    currentFile,
    aspectRatio,
    currentImages,
    previewSize,

    -- * Toggle Field Configuration
    onLabel,
    offLabel,
    onValue,
    offValue,
    checked,

    -- * Select/Radio Options
    addOption,
    addOptionSelected,
    addOptionWithDesc,
    addOptionSelectedWithDesc,

    -- * Validation
    required,
    minLength,
    maxLength,
    pattern',
    customValidation,

    -- * Conditional Building
    when,
    unless,

    -- * Types (re-exports from Types)
    SelectOption (..),
    FormFooterItem (..),
    ImageData (..),

    -- * JS Expressions (for advanced custom validation)
    JSExpr,
    JS.str,
    JS.num,
    JS.int,
    JS.bool,
    JS.var,
    JS.field,
    JS.method,
    JS.raw,
    (JS..&&),
    (JS..||),
    (JS..==),
    (JS..!=),
    (JS..<),
    (JS..<=),
    (JS..>),
    (JS..>=),
    JS.not_,
    JS.checkRequired,
    JS.checkMinLength,
    JS.checkMaxLength,
    JS.checkPattern,
    JS.allOf,
    JS.anyOf,
    JS.renderExpr,
  )
where

--------------------------------------------------------------------------------

import Control.Monad (unless, when)
import Lucid.Form.Builder.Core
  ( FormBuilder,
    audioField,
    cancelButton,
    checkboxField,
    conditional,
    dateField,
    dateTimeField,
    fileField,
    footerContent,
    footerHint,
    footerToggle,
    formSubtitle,
    formTitle,
    hidden,
    imageField,
    imagesField,
    numberField,
    passwordField,
    plain,
    radioField,
    section,
    selectField,
    stagedAudioField,
    stagedImageField,
    submitButton,
    textField,
    textareaField,
    tilesField,
    toggleField,
    urlField,
  )
import Lucid.Form.Builder.Field
  ( FieldBuilder,
    addOption,
    addOptionSelected,
    addOptionSelectedWithDesc,
    addOptionWithDesc,
    aspectRatio,
    buttonText,
    checked,
    currentFile,
    currentImages,
    customValidation,
    description,
    disabled,
    hint,
    label,
    maxLength,
    maxSize,
    minLength,
    offLabel,
    offValue,
    onLabel,
    onValue,
    pattern',
    placeholder,
    previewSize,
    required,
    value,
  )
import Lucid.Form.Builder.JS (JSExpr)
import Lucid.Form.Builder.JS qualified as JS
import Lucid.Form.Builder.Render
  ( FooterLook (..),
    FormConfig (..),
    SectionLook (..),
    defaultFormConfig,
    renderForm,
  )
import Lucid.Form.Builder.Types (FormFooterItem (..), ImageData (..), SelectOption (..))
