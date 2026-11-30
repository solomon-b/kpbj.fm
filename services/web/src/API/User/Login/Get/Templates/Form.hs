{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE QuasiQuotes #-}

module API.User.Login.Get.Templates.Form where

--------------------------------------------------------------------------------

import API.Links (userLinks)
import API.Types
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.PageHeader (pageHeader)
import Data.Maybe (fromMaybe)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.EmailAddress (EmailAddress)
import Lucid qualified
import Lucid.Form.Builder
import Lucid.HTMX
import Servant.Links qualified as Link

--------------------------------------------------------------------------------

userLoginPostUrl :: Text -> Link.URI
userLoginPostUrl = Link.linkURI . userLinks.loginPost . Just

userRegisterGetUrl :: Link.URI
userRegisterGetUrl = Link.linkURI (userLinks.registerGet Nothing Nothing Nothing)

userForgotPasswordGetUrl :: Link.URI
userForgotPasswordGetUrl = Link.linkURI userLinks.forgotPasswordGet

--------------------------------------------------------------------------------

template :: Maybe EmailAddress -> Maybe Text -> Lucid.Html ()
template emailAddress redirectLink =
  let emailValue = maybe "" display emailAddress
      redirectLink' = fromMaybe "/" redirectLink
      postUrl = [i|/#{userLoginPostUrl redirectLink'}|]
   in Lucid.div_
        [class_ $ base [Tokens.fullWidth, "max-w-md", "mx-auto"]]
        do
          Card.card Card.Auth [] do
            pageHeader "LOGIN"

            -- Login form using form builder
            renderForm (loginFormConfig postUrl) (loginForm emailValue)

            -- Register section (outside form)
            registerSection

--------------------------------------------------------------------------------
-- Form Configuration

loginFormConfig :: Text -> FormConfig
loginFormConfig postUrl =
  defaultFormConfig
    { fcAction = postUrl,
      fcMethod = "post",
      -- A target enables HTMX submission. The HX-Redirect header from the POST
      -- handler does the redirect.
      fcHtmxTarget = Just "#main-content"
    }

--------------------------------------------------------------------------------
-- Form Definition

loginForm :: Text -> FormBuilder
loginForm emailValue = do
  textField "email" $ do
    label "Email"
    placeholder "your@email.com"
    value emailValue
    required

  passwordField "password" $ do
    label "Password"
    placeholder "Your password"
    required

  -- Remember me + Forgot password row (custom HTML)
  plain rememberMeRow

  submitButton "LOGIN"

--------------------------------------------------------------------------------
-- Custom Components

rememberMeRow :: Lucid.Html ()
rememberMeRow =
  Lucid.div_ [class_ $ base ["flex", "items-center", "justify-between", Tokens.textSm, "mb-4"]] do
    Lucid.div_ [class_ $ base ["flex", "items-center"]] do
      Lucid.input_ [Lucid.type_ "checkbox", Lucid.id_ "remember", Lucid.name_ "remember", class_ $ base ["mr-2"]]
      Lucid.label_ [Lucid.for_ "remember"] "Remember me"
    Lucid.a_
      [ Lucid.href_ [i|/#{userForgotPasswordGetUrl}|],
        hxGet_ [i|/#{userForgotPasswordGetUrl}|],
        hxSwap_ "innerHTML",
        hxTarget_ "#main-content",
        hxPushUrl_ "true",
        class_ $ base [Tokens.infoText, "hover:underline"]
      ]
      "Forgot password?"

registerSection :: Lucid.Html ()
registerSection =
  Lucid.div_ [class_ $ base ["mt-8", "pt-6", "border-t", Tokens.borderMuted, "text-center", "invisible"]] do
    Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted, Tokens.mb4]] "Don't have an account yet?"
    Button.render
      ( Button.defaults
          & Button.bare Button.Success
          & Button.large
          & Button.square
          & Button.pageLink "#"
          & Button.with
            [ hxGet_ [i|/#{userRegisterGetUrl}|],
              hxSwap_ "innerHTML",
              hxTarget_ "#main-content",
              hxPushUrl_ "true",
              class_ $ base ["inline-block"]
            ]
      )
      "CREATE ACCOUNT"
