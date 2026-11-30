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
import Component.Card qualified as Card
import Component.PageHeader (pageHeader)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_, tablet)
import Design.Tokens qualified as Tokens
import Domain.Types.DisplayName (DisplayName)
import Domain.Types.EmailAddress (EmailAddress)
import Domain.Types.FullName (FullName)
import Lucid qualified
import Lucid.Alpine
import Lucid.Form.Builder
import Lucid.HTMX
import Servant.Links qualified as Link
import Turnstile.Types (SiteKey (..))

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
  footerContent (foldMap captchaWidget mSiteKey)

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

-- | The Cloudflare Turnstile widget.
--
-- The widget puts a hidden @cf-turnstile-response@ field in this element, so
-- the element must be inside the form.
--
-- The render is explicit because the page can arrive in an HTMX swap, after
-- the Turnstile script scanned the document. Alpine runs @x-init@ for a full
-- page load and for a swap. The script tag is added one time, so @api.js@
-- loads one time for each full page load.
--
-- Below the tablet width, the element fills the footer row and the submit
-- button is below it. From the tablet width up, the element is 300 px wide at
-- the left of the row, and the button is at the right.
--
-- See <https://developers.cloudflare.com/turnstile/get-started/client-side-rendering/>.
captchaWidget :: SiteKey -> Lucid.Html ()
captchaWidget (SiteKey siteKey) =
  Lucid.div_
    [ class_ $ base ["w-full", "mr-auto"] >> tablet ["max-w-[300px]"],
      Lucid.data_ "sitekey" siteKey,
      Lucid.data_ "theme" captchaTheme,
      Lucid.data_ "size" captchaSize,
      xInit_
        [i|
const el = $el;
const render = () => {
  if (!document.body.contains(el)) return;
  turnstile.render(el, { sitekey: el.dataset.sitekey, theme: el.dataset.theme, size: el.dataset.size });
};
if (window.turnstile) {
  render();
} else {
  let script = document.getElementById('turnstile-script');
  if (!script) {
    script = document.createElement('script');
    script.id = 'turnstile-script';
    script.src = 'https://challenges.cloudflare.com/turnstile/v0/api.js?render=explicit';
    script.async = true;
    document.head.appendChild(script);
  }
  script.addEventListener('load', render);
}
|]
    ]
    mempty

-- | The color theme of the widget: @auto@, @light@, or @dark@. @auto@ follows
-- the setting of the operating system, not the theme of the site.
captchaTheme :: Text
captchaTheme = "auto"

-- | The size of the widget: @normal@ (300 by 65 px), @flexible@ (the width of
-- its element, 300 px minimum), or @compact@ (150 by 140 px).
captchaSize :: Text
captchaSize = "flexible"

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
