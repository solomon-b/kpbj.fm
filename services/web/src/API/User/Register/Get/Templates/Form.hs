{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE QuasiQuotes #-}

module API.User.Register.Get.Templates.Form
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Links (apiLinks, userLinks)
import API.Types
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Captcha qualified as Captcha
import Component.Card qualified as Card
import Component.PageHeader (pageHeader)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.DisplayName (DisplayName)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.FullName (FullName)
import Lucid qualified
import Lucid.Form.Builder
import Lucid.HTMX
import Servant.Links qualified as Link
import Turnstile.Types (SiteKey)

--------------------------------------------------------------------------------

userRegisterPostUrl :: Link.URI
userRegisterPostUrl = Link.linkURI userLinks.registerPost

userLoginGetUrl :: Link.URI
userLoginGetUrl = Link.linkURI (userLinks.loginGet Nothing Nothing)

privacyPolicyGetUrl :: Link.URI
privacyPolicyGetUrl = Link.linkURI apiLinks.privacyPolicyGet

termsOfServiceGetUrl :: Link.URI
termsOfServiceGetUrl = Link.linkURI apiLinks.termsOfServiceGet

--------------------------------------------------------------------------------

template :: Maybe SiteKey -> Maybe DisplayName -> Maybe FullName -> Maybe EmailAddress -> Maybe Text -> Lucid.Html ()
template mSiteKey mDisplayName mFullName mEmailAddress _redirectLink =
  let displayNameValue = maybe "" display mDisplayName
      fullNameValue = maybe "" display mFullName
      emailValue = maybe "" display mEmailAddress
      postUrl = [i|/#{userRegisterPostUrl}|]
   in Lucid.div_
        [class_ $ base ["max-w-2xl", "mx-auto"]]
        do
          Card.card Card.Auth [] do
            pageHeader "CREATE ACCOUNT"

            -- Registration form using form builder
            renderForm (registerFormConfig postUrl) (registerForm mSiteKey displayNameValue fullNameValue emailValue)

            -- Login section (outside form)
            loginSection

--------------------------------------------------------------------------------
-- Form Configuration

registerFormConfig :: Text -> FormConfig
registerFormConfig postUrl =
  defaultFormConfig
    { fcAction = postUrl,
      fcMethod = "post",
      fcHtmxTarget = Just "#main-content"
    }

--------------------------------------------------------------------------------
-- Form Definition

registerForm :: Maybe SiteKey -> Text -> Text -> Text -> FormBuilder
registerForm mSiteKey displayNameValue fullNameValue emailValue = do
  -- Personal info section
  textField "fullName" $ do
    label "Full Name"
    placeholder "Your full name"
    value fullNameValue
    required

  textField "email" $ do
    label "Email Address"
    placeholder "your@email.com"
    value emailValue
    hint "We'll use this for account notifications and important updates"
    required

  -- Account info section
  textField "displayName" $ do
    label "Display Name"
    placeholder "Choose a display name"
    value displayNameValue
    hint "This is the name that will appear on your profile"
    required

  passwordField "password" $ do
    label "Password"
    placeholder "Create a secure password"
    required

  passwordField "confirmPassword" $ do
    label "Confirm Password"
    placeholder "Confirm your password"
    required

  -- Password requirements info
  plain passwordRequirements

  -- Newsletter subscription
  checkboxField "newsletter" $ do
    label "Subscribe to our newsletter"
    description $ Lucid.toHtml ("Get updates about shows, events, and station news" :: Text)

  -- Terms acceptance
  checkboxField "terms" $ do
    label "I agree to the Terms of Service and Privacy Policy"
    description termsDescription
    required

  -- CAPTCHA, at the left of the submit button. With no site key there is no
  -- widget, and the server rejects the form.
  footerContent (foldMap Captcha.footerWidget mSiteKey)

  submitButton "CREATE MY ACCOUNT"

--------------------------------------------------------------------------------
-- Custom Components

passwordRequirements :: Lucid.Html ()
passwordRequirements =
  Lucid.div_ [class_ $ base [Tokens.bgAlt, "border", Tokens.borderMuted, Tokens.p3, Tokens.textXs, "mb-4"]] do
    Lucid.div_ [class_ $ base [Tokens.fontBold, "mb-1"]] "Password Requirements:"
    Lucid.div_ "• At least 8 characters long"
    Lucid.div_ "• Include uppercase and lowercase letters"
    Lucid.div_ "• Include at least one number"

termsDescription :: Lucid.Html ()
termsDescription = do
  Lucid.span_ "By creating an account, you agree to our "
  Lucid.a_
    [ Lucid.href_ [i|/#{termsOfServiceGetUrl}|],
      hxGet_ [i|/#{termsOfServiceGetUrl}|],
      hxSwap_ "innerHTML",
      hxTarget_ "#main-content",
      hxPushUrl_ "true",
      class_ $ base [Tokens.infoText, "hover:underline"]
    ]
    "Terms of Service"
  Lucid.span_ " and "
  Lucid.a_
    [ Lucid.href_ [i|/#{privacyPolicyGetUrl}|],
      hxGet_ [i|/#{privacyPolicyGetUrl}|],
      hxSwap_ "innerHTML",
      hxTarget_ "#main-content",
      hxPushUrl_ "true",
      class_ $ base [Tokens.infoText, "hover:underline"]
    ]
    "Privacy Policy"

loginSection :: Lucid.Html ()
loginSection =
  Lucid.div_ [class_ $ base ["mt-8", "pt-6", "border-t", Tokens.borderMuted, "text-center"]] do
    Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb4]] "Already have an account?"
    Button.render
      ( Button.defaults
          & Button.bare Button.Info
          & Button.large
          & Button.square
          & Button.pageLink [i|/#{userLoginGetUrl}|]
          & Button.with
            [ hxGet_ [i|/#{userLoginGetUrl}|],
              hxSwap_ "innerHTML",
              hxTarget_ "#main-content",
              hxPushUrl_ "true",
              class_ $ base ["inline-block"]
            ]
      )
      "LOGIN"
