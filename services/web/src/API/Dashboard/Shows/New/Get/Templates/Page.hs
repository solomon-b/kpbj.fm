{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Shows.New.Get.Templates.Page
  ( template,
  )
where

--------------------------------------------------------------------------------

import API.Links (apiLinks)
import API.Types
import Component.Form.Hints (markdownHint)
import Component.Form.HostSelect (hostSelect)
import Component.ScheduleEditor (ScheduleEditorData (..), renderScheduleEditor)
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text (Text)
import Design (base, class_)
import Design.Tokens qualified as T
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.Form.Builder
import Lucid.HTMX
import Servant.Links qualified as Links

--------------------------------------------------------------------------------

dashboardShowsGetUrl :: Links.URI
dashboardShowsGetUrl = Links.linkURI $ apiLinks.dashboard.admin.shows.list Nothing Nothing Nothing False

dashboardShowsNewPostUrl :: Links.URI
dashboardShowsNewPostUrl = Links.linkURI apiLinks.dashboard.admin.shows.newPost

--------------------------------------------------------------------------------

-- | New show form template using V2 FormBuilder
template :: [UserMetadata.UserWithMetadata] -> Lucid.Html ()
template eligibleHosts = do
  renderFormHeader
  renderForm config form
  where
    postUrl :: Text
    postUrl = [i|/#{dashboardShowsNewPostUrl}|]

    backUrl :: Text
    backUrl = [i|/#{dashboardShowsGetUrl}|]

    config :: FormConfig
    config =
      defaultFormConfig
        { fcAction = postUrl,
          fcMethod = "post",
          fcHtmxTarget = Just "#main-content",
          fcFooterLook = DashboardFooter,
          fcSectionLook = CardSections,
          fcHtmxSwap = Just "innerHTML"
        }

    form :: FormBuilder
    form = do
      -- Basic Information Section
      section "BASIC INFORMATION" $ do
        textField "title" $ do
          label "Show Title"
          placeholder "e.g. Industrial Depths"
          required
          minLength 3
          maxLength 200

        textareaField "description" 6 $ do
          label "Description"
          placeholder "Describe your show. What kind of music do you play? What's your show's vibe?"
          hint markdownHint
          maxLength 5000

        textField "tags" $ do
          label "Tags"
          placeholder "e.g. Techno, Ambient, Experimental, Hip-Hop"
          hint "Comma-separated tags for categorization and filtering"
          maxLength 500

      -- Schedule & Settings Section
      section "SCHEDULE & SETTINGS" $ do
        selectField "status" $ do
          label "Show Status"
          hint "Active shows appear on the shows page"
          required
          addOptionSelected "active" "Active"
          addOption "inactive" "Inactive"

      -- Artwork & Branding Section
      section "ARTWORK & BRANDING" $ do
        imageField "logo_file" $ do
          label "Logo Image"
          maxSize 10
          aspectRatio (4, 3)

      -- Hosts Section
      section "HOSTS" $ do
        plain $ hostSelect eligibleHosts Set.empty

      -- Schedule Section
      section "SCHEDULE" $ do
        plain $ do
          Lucid.p_
            [class_ $ base [T.textSm, T.fgMuted, T.mb4]]
            "Set the recurring schedule for this show."
          renderScheduleEditor (ScheduleEditorData "null" "" "")

      cancelButton backUrl "CANCEL"
      submitButton "CREATE SHOW"

--------------------------------------------------------------------------------
-- Form Header (rendered OUTSIDE <form>)

renderFormHeader :: Lucid.Html ()
renderFormHeader =
  Lucid.section_ [class_ $ base [T.bgInverse, T.fgInverse, T.p6, T.mb8, T.fullWidth]] $ do
    Lucid.div_ [class_ $ base ["flex", "items-center", "justify-between"]] $ do
      Lucid.div_ $ do
        Lucid.h1_ [class_ $ base [T.text2xl, T.fontBold, T.mb2]] "CREATE NEW SHOW"
        Lucid.div_
          [class_ $ base [T.fgMuted, T.textSm]]
          "Add a new show to the station"
      Lucid.div_ $ do
        Lucid.a_
          [ Lucid.href_ [i|/#{dashboardShowsGetUrl}|],
            hxGet_ [i|/#{dashboardShowsGetUrl}|],
            hxTarget_ "#main-content",
            hxPushUrl_ "true",
            class_ $ base [T.infoText, "hover:opacity-80", T.textSm, "underline"]
          ]
          "← BACK TO SHOWS"
