{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The form that sends a message to a group of dashboard users.
module API.Dashboard.Notifications.New.Get.Templates
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Dashboard.Notifications.New.Post.Route (messageRoles)
import API.Links (dashboardNotificationsLinks, rootLink)
import API.Types (DashboardNotificationsRoutes (..))
import Component.Field qualified as Field
import Component.Input qualified as Input
import Data.Foldable (for_)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Effects.Database.Tables.Shows qualified as Shows
import Lucid qualified
import Lucid.Alpine (xShow_)
import Lucid.Form.Builder

--------------------------------------------------------------------------------

-- | The form. The role select and the show select show only when the user
-- selects their audience.
template ::
  -- | The active shows
  [Shows.Model] ->
  Lucid.Html ()
template activeShows =
  renderForm config form
  where
    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = rootLink dashboardNotificationsLinks.newPost,
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcSectionLook = CardSections
        }

    form :: FormBuilder
    form = do
      formTitle "NEW MESSAGE"
      formSubtitle "The message goes to the dashboard of each user in the audience."

      section "MESSAGE" $ do
        textField "title" $ do
          label "Title"
          hint "200 characters maximum."
          required
        textareaField "body" 8 $ do
          label "Message"
          hint "Plain text. The line breaks stay. 5000 characters maximum."
          required

      section "AUDIENCE" $ do
        radioField "audience" $ do
          label "Send To"
          required
          addOptionSelectedWithDesc "all_hosts" "All hosts" "Every host, staff member, and admin."
          addOptionWithDesc "role" "One role" "The users with the role or a role above it."
          addOptionWithDesc "show" "The hosts of one show" "The hosts of one active show."
        plain $
          audienceSelect "role" "role" "Role" "Select a role" $
            [(display role, display role) | role <- messageRoles]
        plain $
          audienceSelect "show" "show_id" "Show" "Select a show" $
            [(display activeShow.id, activeShow.title) | activeShow <- activeShows]

      cancelButton (rootLink (dashboardNotificationsLinks.list False Nothing)) "CANCEL"
      submitButton "SEND MESSAGE"

-- | A select that shows only when the audience radio has the value.
--
-- The form builder has no field that Alpine shows and hides, so the select
-- is custom HTML from the form components. The form state of the radio,
-- @fields.audience.value@, controls it.
audienceSelect ::
  -- | The audience value that shows the select
  Text ->
  -- | Name of the select
  Text ->
  -- | Label
  Text ->
  -- | The text of the empty option
  Text ->
  -- | The value and the text of each option
  [(Text, Text)] ->
  Lucid.Html ()
audienceSelect audience name labelText emptyText options =
  Lucid.div_ [xShow_ [i|fields.audience.value === '#{audience}'|], Lucid.style_ "display: none;"] $
    Field.field [] $ do
      Field.label Field.Enabled [Lucid.for_ name] (Lucid.toHtml labelText)
      Input.select [Lucid.name_ name, Lucid.id_ name] $ do
        Lucid.option_ [Lucid.value_ "", Lucid.disabled_ "", Lucid.selected_ ""] (Lucid.toHtml emptyText)
        for_ options $ \(optionValue, optionText) ->
          Lucid.option_ [Lucid.value_ optionValue] (Lucid.toHtml optionText)
