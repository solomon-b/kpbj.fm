{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE QuasiQuotes #-}

-- | The host select of the show forms: a list of users with a checkbox for
-- each one, and a search field that filters the list.
--
-- The new show form and the edit show form use it. Each checked box sends
-- one @hosts@ value with the id of the user.
module Component.Form.HostSelect
  ( hostSelect,
  )
where

--------------------------------------------------------------------------------

import Component.Field qualified as Field
import Component.Input qualified as Input
import Data.List (partition)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.Alpine
import Lucid.Base qualified as LucidBase

--------------------------------------------------------------------------------

-- | The host select. The current hosts come first, and their boxes are
-- checked.
hostSelect ::
  -- | The users that can host a show
  [UserMetadata.UserWithMetadata] ->
  -- | The ids of the current hosts. A new show has none.
  Set User.Id ->
  Lucid.Html ()
hostSelect eligibleHosts currentHostIds =
  Lucid.div_ [xData_ "{ search: '' }"] $ do
    Field.groupLabel "Assign Hosts"
    Field.hintAbove "Select one or more hosts for this show. Regular users will be automatically promoted to Host role."

    -- Search input
    Lucid.div_ [class_ $ base [Tokens.mb2]] $
      Input.input
        [ Lucid.type_ "text",
          Lucid.placeholder_ "Search by name or email...",
          LucidBase.makeAttributes "aria-label" "Search hosts",
          xModel_ "search"
        ]

    -- Results container
    Lucid.div_ [class_ $ base [Tokens.bgAlt, "border", Tokens.borderMuted, "rounded"]] $ do
      Lucid.div_ [class_ $ base ["border-b", Tokens.borderMuted, Tokens.px3, Tokens.py2, Tokens.textSm, Tokens.fgMuted]] $
        Lucid.toHtml hostCount

      -- Scrollable host list
      Lucid.div_ [class_ $ base ["max-h-64", "overflow-y-auto"]] $
        mapM_ (hostOption currentHostIds) (currentHosts <> otherHosts)
  where
    (currentHosts, otherHosts) = partition (\h -> Set.member h.uwmUserId currentHostIds) eligibleHosts

    hostCount :: Text
    hostCount = case length eligibleHosts of
      1 -> "1 host available"
      n -> [i|#{n} hosts available|]

-- | One user of the list, with a checkbox.
hostOption :: Set User.Id -> UserMetadata.UserWithMetadata -> Lucid.Html ()
hostOption currentHostIds user =
  let userId = user.uwmUserId
      displayName = display user.uwmDisplayName
      email = display user.uwmEmail
      roleText = display user.uwmUserRole
      userIdText = display userId
      isCurrentHost = Set.member userId currentHostIds
      -- Alpine.js filter condition - check if search matches name or email
      filterCondition =
        [i|search === '' || '#{displayName}'.toLowerCase().includes(search.toLowerCase()) || '#{email}'.toLowerCase().includes(search.toLowerCase())|]
   in Lucid.div_
        [ class_ $ base ["border-b", Tokens.borderMuted, Tokens.p3, Tokens.hoverBg, "cursor-pointer"],
          xShow_ filterCondition,
          xBindClass_ [i|{ '#{Tokens.infoBg}': $refs.host_#{userIdText}?.checked }|]
        ]
        $ Lucid.div_ [class_ $ base ["flex", "items-center"]]
        $ do
          Lucid.input_ $
            [ Lucid.type_ "checkbox",
              Lucid.name_ "hosts",
              Lucid.id_ [i|host_#{userIdText}|],
              Lucid.value_ userIdText,
              class_ $ base ["mr-3"],
              xRef_ [i|host_#{userIdText}|]
            ]
              <> [Lucid.checked_ | isCurrentHost]
          Lucid.label_ [Lucid.for_ [i|host_#{userIdText}|], class_ $ base ["flex-1", "cursor-pointer"]] $ do
            Lucid.div_ [class_ $ base [Tokens.fontBold]] $ Lucid.toHtml displayName
            Lucid.div_ [class_ $ base [Tokens.textSm, Tokens.fgMuted]] $
              Lucid.toHtml $
                email <> " • " <> roleText <> if isCurrentHost then " • Current host" else ""
