{-# LANGUAGE QuasiQuotes #-}

module API.Dashboard.Users.Detail.Get.Templates.Page where

--------------------------------------------------------------------------------

import API.Dashboard.Users.Get.Templates.Page (renderRoleBadge)
import API.Links (dashboardMissingEpisodesLink)
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Control.Monad (forM_, unless, when)
import Data.Maybe (fromMaybe, isJust)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Design (base, class_, tablet)
import Design.Tokens qualified as Tokens
import Domain.Attendance (Tally (..), missedSlots, tallySlot)
import Domain.Types.StorageBackend (StorageBackend, buildMediaUrl)
import Domain.Types.Timezone (utcToPacific)
import Effects.Database.Tables.Episodes qualified as Episodes
import Effects.Database.Tables.ShowSchedule (PastSlot (..))
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Servant.Links qualified as Links

template ::
  StorageBackend ->
  User.Model ->
  UserMetadata.Model ->
  [Shows.Model] ->
  [Episodes.Model] ->
  -- | The finished slots in the air record that the user was a host of
  [PastSlot] ->
  Lucid.Html ()
template backend user metadata userShows userEpisodes hostedSlots = do
  -- User profile section
  Card.section Card.Detail [Tokens.mb6] $ do
    -- Avatar and name
    Lucid.div_ [class_ $ base ["flex", "items-center", Tokens.gap6]] $ do
      renderHeaderAvatar backend metadata.mAvatarUrl
      Lucid.div_ $ do
        Lucid.h2_ [class_ $ base [Tokens.text2xl, Tokens.fontBold, Tokens.mb2]] $
          Lucid.toHtml (display metadata.mDisplayName)
        Lucid.p_ [class_ $ base [Tokens.fgMuted]] $
          Lucid.toHtml (display user.mEmail)
    renderFields metadata

  -- Shows section
  unless (null userShows) $
    renderSection "SHOWS" $
      Lucid.div_ [class_ $ base ["space-y-4"]] $
        mapM_ renderShowCard userShows

  -- Missed episodes section
  unless (null hostedSlots) $
    renderSection "MISSED EPISODES" $
      renderMissedEpisodes hostedSlots

  -- Episodes section
  unless (null userEpisodes) $
    renderSection "RECENT EPISODES" $
      Lucid.div_ [class_ $ base ["space-y-4"]] $
        mapM_ renderEpisodeCard userEpisodes

-- | A section of the page: a detail card with a title.
renderSection :: Text -> Lucid.Html () -> Lucid.Html ()
renderSection title content =
  Card.section Card.Detail [Tokens.mb6] $ do
    Lucid.h3_ [class_ $ base [Tokens.textLg, Tokens.fontBold, "mb-3"]] (Lucid.toHtml title)
    content

-- | The fields of the user below the name: one column on a narrow window, and
-- two columns on a wider one.
renderFields :: UserMetadata.Model -> Lucid.Html ()
renderFields metadata =
  Lucid.dl_
    [ class_ $ do
        base ["grid", "grid-cols-1", Tokens.gap4, Tokens.textSm, "mt-4", "pt-4", "border-t", Tokens.borderMuted]
        tablet ["grid-cols-2"]
    ]
    $ do
      renderField "Full Name" (Lucid.toHtml (display metadata.mFullName))
      renderField "Role" (renderRoleBadge metadata.mUserRole)

-- | The count of the slots that the user missed, each missed slot, and a link
-- to the missing episodes page.
renderMissedEpisodes :: [PastSlot] -> Lucid.Html ()
renderMissedEpisodes hostedSlots = do
  let tally = foldMap tallySlot hostedSlots
      reportUri = Links.linkURI dashboardMissingEpisodesLink
  Lucid.p_ [class_ $ base [Tokens.fontBold, Tokens.mb4]] $
    Lucid.toHtml (display tally.tMissed <> " of " <> display tally.tTotal <> " slots missed since the air record started")
  Lucid.ul_ [class_ $ base [Tokens.textSm, Tokens.mb4]] $
    forM_ (missedSlots hostedSlots) $ \slot ->
      Lucid.li_ $ do
        Lucid.toHtml (formatTime defaultTimeLocale "%a, %b %d, %Y" (utcToPacific slot.psStart))
        Lucid.span_ [class_ $ base [Tokens.fgMuted]] " · "
        Lucid.toHtml slot.psShowTitle
  Button.render (Button.defaults & Button.small & Button.dashboardLink [i|/#{reportUri}|]) "Missing Episodes"

-- | One field of a description list.
renderField :: Text -> Lucid.Html () -> Lucid.Html ()
renderField label value =
  Lucid.div_ $ do
    Lucid.dt_ [class_ $ base [Tokens.fontBold, Tokens.fgMuted, "mb-1"]] $ Lucid.toHtml label
    Lucid.dd_ [] value

renderHeaderAvatar :: StorageBackend -> Maybe Text -> Lucid.Html ()
renderHeaderAvatar backend mAvatarPath =
  case mAvatarPath of
    Nothing ->
      -- Placeholder avatar
      Lucid.div_
        [ class_ $ base ["w-20", "h-20", "rounded-full", Tokens.bgAlt, Tokens.border2, Tokens.borderDefault, "flex", "items-center", "justify-center"]
        ]
        $ Lucid.span_ [class_ $ base [Tokens.text2xl, Tokens.fgMuted]] "?"
    Just path ->
      Lucid.img_
        [ Lucid.src_ (buildMediaUrl backend path),
          Lucid.alt_ "User avatar",
          class_ $ base ["w-20", "h-20", "rounded-full", "object-cover", Tokens.border2, Tokens.borderDefault]
        ]

-- | A show of the user. The card is not a link, so it has no hover color.
renderShowCard :: Shows.Model -> Lucid.Html ()
renderShowCard showModel =
  Card.card Card.Inset [] $
    Lucid.h4_ [class_ $ base [Tokens.fontBold]] $
      Lucid.toHtml showModel.title

-- | An episode of the user. The card is not a link, so it has no hover color.
renderEpisodeCard :: Episodes.Model -> Lucid.Html ()
renderEpisodeCard episode =
  Card.card Card.Inset [] $ do
    Lucid.div_ [class_ $ base ["flex", "items-center", Tokens.gap2]] $ do
      Lucid.h4_ [class_ $ base [Tokens.fontBold]] $
        Lucid.toHtml (("Episode " <> show episode.episodeNumber) :: String)
      -- Show archived status if applicable
      when (isJust episode.deletedAt) $
        Badge.badge Badge.Compact Badge.Neutral "Archived"
    when (isJust episode.publishedAt) $
      Lucid.p_ [class_ $ base [Tokens.fgMuted, Tokens.textSm, "mt-1"]] $
        Lucid.toHtml $
          "Published: " <> formatDate (fromMaybe episode.createdAt episode.publishedAt)

formatDate :: UTCTime -> String
formatDate = formatTime defaultTimeLocale "%Y-%m-%d %l:%M %p"
