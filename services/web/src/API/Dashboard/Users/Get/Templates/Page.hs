{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE ViewPatterns #-}

module API.Dashboard.Users.Get.Templates.Page
  ( template,
    itemsFragment,
    renderUserRow,
    renderRoleBadge,
  )
where

--------------------------------------------------------------------------------

import API.Links (dashboardUsersLinks)
import API.Types
import App.Dashboard.Page qualified as Dashboard
import App.Pagination (pager)
import Component.Badge qualified as Badge
import Component.Button ((&))
import Component.Button qualified as Button
import Component.Card qualified as Card
import Component.Pager (Pager)
import Component.Table
  ( ColumnAlign (..),
    ColumnHeader (..),
    IndexTableConfig (..),
    clickableCellAttrs,
    renderIndexTable,
    renderTableFragment,
    rowAttrs,
  )
import Component.TopBar (Option (..))
import Component.TopBar qualified as TopBar
import Control.Monad (when)
import Data.Maybe (isJust, isNothing)
import Data.String.Interpolate (i)
import Data.Text (Text)
import Data.Text.Display (display)
import Data.Time (UTCTime, defaultTimeLocale, formatTime, toGregorian, utctDay)
import Design (base, class_)
import Design.Tokens qualified as Tokens
import Domain.Types.Filter (Filter (..))
import Domain.Types.Page (Page (..))
import Domain.Types.UserSortBy (UserSortBy (..))
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Lucid qualified
import Lucid.HTMX
import Servant.Links qualified as Links

-- | The filter form of the top bar.
filtersUI :: Maybe Text -> Maybe UserMetadata.UserRole -> UserSortBy -> Lucid.Html ()
filtersUI queryFilter roleFilter sortBy =
  TopBar.filters [i|/#{dashboardUsersGetUrl}|] $ do
    TopBar.search "q" "Search..." queryFilter
    TopBar.select
      "role"
      [ Option "" "All Roles" (isNothing roleFilter),
        Option "User" "User" (roleFilter == Just UserMetadata.User),
        Option "Host" "Host" (roleFilter == Just UserMetadata.Host),
        Option "Staff" "Staff" (roleFilter == Just UserMetadata.Staff),
        Option "Admin" "Admin" (roleFilter == Just UserMetadata.Admin)
      ]
    TopBar.select
      "sort"
      [ Option "newest" "Newest" (sortBy == JoinDateNewest),
        Option "oldest" "Oldest" (sortBy == JoinDateOldest),
        Option "name" "Name A-Z" (sortBy == NameAZ),
        Option "shows" "Show Count" (sortBy == ShowCount),
        Option "status" "Status" (sortBy == StatusSuspended)
      ]
  where
    dashboardUsersGetUrl :: Links.URI
    dashboardUsersGetUrl = Links.linkURI $ dashboardUsersLinks.list Nothing Nothing Nothing Nothing

-- | Users list template: the filters for the top bar, and the table.
template ::
  -- | Viewer's user ID (to prevent self-deletion)
  User.Id ->
  -- | Viewer's role (for permission checks)
  UserMetadata.UserRole ->
  UTCTime ->
  Page UserMetadata.UserWithMetadata ->
  Maybe Text ->
  Maybe UserMetadata.UserRole ->
  UserSortBy ->
  Dashboard.Page
template viewerId viewerRole now page maybeQuery maybeRoleFilter sortBy = Dashboard.page (Dashboard.TopBar (filtersUI maybeQuery maybeRoleFilter sortBy) mempty) $ do
  -- User table or empty state
  Card.section Card.TablePanel [Tokens.mb8] $
    if null (pageItems page)
      then renderEmptyState maybeQuery
      else
        renderIndexTable
          IndexTableConfig
            { itcBodyId = "users-table-body",
              itcHeaders = usersHeaders,
              itcPager = Just (usersPager maybeQuery maybeRoleFilter sortBy page)
            }
          (userRows viewerId viewerRole now page)

  -- Stable swap target for the one-time "reset password" modal. Rendered once
  -- outside the table so it is unaffected by infinite-scroll row fragments; the
  -- admin action swaps the modal fragment into it.
  Lucid.div_ [Lucid.id_ "reset-password-modal"] mempty

-- | The response to a scroll request: the user rows of one page, then the
-- sentinel row or the end row.
itemsFragment ::
  -- | Viewer's user ID (to prevent self-deletion)
  User.Id ->
  -- | Viewer's role (for permission checks)
  UserMetadata.UserRole ->
  UTCTime ->
  Page UserMetadata.UserWithMetadata ->
  Maybe Text ->
  Maybe UserMetadata.UserRole ->
  UserSortBy ->
  Lucid.Html ()
itemsFragment viewerId viewerRole now page maybeQuery maybeRoleFilter sortBy =
  renderTableFragment
    (length usersHeaders)
    (usersPager maybeQuery maybeRoleFilter sortBy page)
    (userRows viewerId viewerRole now page)

-- | The column headers of the users table.
usersHeaders :: [ColumnHeader]
usersHeaders =
  [ ColumnHeader "Display Name" AlignLeft,
    ColumnHeader "Email" AlignLeft,
    ColumnHeader "Role" AlignLeft,
    ColumnHeader "Status" AlignLeft,
    ColumnHeader "Member Since" AlignLeft,
    ColumnHeader "" AlignCenter
  ]

-- | The rows of the users on the page.
userRows :: User.Id -> UserMetadata.UserRole -> UTCTime -> Page UserMetadata.UserWithMetadata -> Lucid.Html ()
userRows viewerId viewerRole now = mapM_ (renderUserRow viewerId viewerRole now)

-- | The pager of the users list. Each page link keeps the filters.
usersPager :: Maybe Text -> Maybe UserMetadata.UserRole -> UserSortBy -> Page a -> Pager
usersPager maybeQuery maybeRoleFilter sortBy =
  pager $ \number ->
    dashboardUsersLinks.list
      (Just number)
      (Just . Filter $ maybeQuery)
      (Just . Filter $ maybeRoleFilter)
      maybeSortFilter
  where
    maybeSortFilter = if sortBy == JoinDateNewest then Nothing else Just (Filter (Just sortBy))

renderUserRow ::
  -- | Viewer's user ID (to prevent self-deletion)
  User.Id ->
  -- | Viewer's role (for permission checks)
  UserMetadata.UserRole ->
  UTCTime ->
  UserMetadata.UserWithMetadata ->
  Lucid.Html ()
renderUserRow viewerId viewerRole now user =
  let userId = user.uwmUserId
      displayName = user.uwmDisplayName
      email = user.uwmEmail
      userRole = user.uwmUserRole
      createdAt = user.uwmUserCreatedAt
      suspendedAt = user.uwmSuspendedAt
      userDetailUri = Links.linkURI $ dashboardUsersLinks.detail userId
      userDetailUrl = [i|/#{userDetailUri}|]
      userEditUrl = Links.linkURI $ dashboardUsersLinks.editGet userId
      userDeleteUrl = Links.linkURI $ dashboardUsersLinks.delete userId
      userSuspendUrl = Links.linkURI $ dashboardUsersLinks.suspendPost userId
      userUnsuspendUrl = Links.linkURI $ dashboardUsersLinks.unsuspendPost userId
      userResetPasswordUrl = Links.linkURI $ dashboardUsersLinks.resetPasswordPost userId
      userIdText = display userId
      rowId = [i|user-row-#{userIdText}|]
      deleteConfirmMessage =
        "Are you sure you want to delete user \""
          <> display displayName
          <> "\" ("
          <> display email
          <> ")? This action cannot be undone."
      suspendConfirmMessage =
        "Are you sure you want to suspend user \""
          <> display displayName
          <> "\"? They will see a warning banner and cannot perform host actions."
      unsuspendConfirmMessage =
        "Are you sure you want to unsuspend user \""
          <> display displayName
          <> "\"? They will regain full access to their account."
      resetPasswordConfirmMessage =
        "Generate a new password for \""
          <> display displayName
          <> "\" and sign them out of all sessions? You'll see the new password once."
      isSuspended = isJust suspendedAt
      rowTarget = "#" <> rowId
      suspendButton =
        if isSuspended
          then
            Button.render
              ( Button.defaults
                  & Button.with
                    [ hxPost_ [i|/#{userUnsuspendUrl}|],
                      hxTarget_ rowTarget,
                      hxSwap_ "outerHTML",
                      hxConfirm_ unsuspendConfirmMessage
                    ]
              )
              "Unsuspend"
          else
            Button.render
              ( Button.defaults
                  & Button.with
                    [ hxPost_ [i|/#{userSuspendUrl}|],
                      hxTarget_ rowTarget,
                      hxSwap_ "outerHTML",
                      hxConfirm_ suspendConfirmMessage,
                      hxVals_ "{\"reason\": \"Suspended by admin\"}"
                    ]
              )
              "Suspend"
   in do
        Lucid.tr_ (rowAttrs rowId) $ do
          Lucid.td_ (clickableCellAttrs userDetailUrl) $
            Lucid.span_ [class_ $ base [Tokens.fontBold]] $
              Lucid.toHtml (display displayName)

          Lucid.td_ (clickableCellAttrs userDetailUrl) $
            Lucid.toHtml (display email)

          Lucid.td_ (clickableCellAttrs userDetailUrl) $
            renderRoleBadge userRole

          Lucid.td_ (clickableCellAttrs userDetailUrl) $
            renderStatusBadge suspendedAt

          Lucid.td_ (clickableCellAttrs userDetailUrl) $ do
            Lucid.div_ [class_ $ base [Tokens.textSm]] $ Lucid.toHtml (formatMonthYear createdAt)
            Lucid.div_ [class_ $ base ["text-xs", Tokens.fgMuted]] $ Lucid.toHtml (formatRelativeTime now createdAt)

          Lucid.td_ [class_ $ base [Tokens.p4, Tokens.textSm, "text-center"]] $
            Button.group $ do
              Button.render (Button.defaults & Button.dashboardLink [i|/#{userEditUrl}|]) "Edit"
              suspendButton
              when (viewerRole == UserMetadata.Admin) $
                Button.render
                  ( Button.defaults
                      & Button.with
                        [ hxPost_ [i|/#{userResetPasswordUrl}|],
                          hxTarget_ "#reset-password-modal",
                          hxSwap_ "innerHTML",
                          hxConfirm_ resetPasswordConfirmMessage
                        ]
                  )
                  "Reset Password"
              when (viewerRole == UserMetadata.Admin && viewerId /= userId) $
                Button.render
                  ( Button.defaults
                      & Button.danger
                      & Button.with
                        [ hxDelete_ [i|/#{userDeleteUrl}|],
                          hxTarget_ rowTarget,
                          hxSwap_ "outerHTML",
                          hxConfirm_ deleteConfirmMessage
                        ]
                  )
                  "Delete"

renderRoleBadge :: UserMetadata.UserRole -> Lucid.Html ()
renderRoleBadge = \case
  UserMetadata.Admin -> Badge.badge Badge.Regular Badge.Error "Admin"
  UserMetadata.Staff -> Badge.badge Badge.Regular Badge.Warning "Staff"
  UserMetadata.Host -> Badge.badge Badge.Regular Badge.Info "Host"
  UserMetadata.User -> Badge.badge Badge.Regular Badge.Plain "User"

renderStatusBadge :: Maybe UTCTime -> Lucid.Html ()
renderStatusBadge = \case
  Nothing -> Badge.badge Badge.Regular Badge.Success "Active"
  Just _ -> Badge.badge Badge.Regular Badge.Warning "Suspended"

renderEmptyState :: Maybe Text -> Lucid.Html ()
renderEmptyState maybeQuery = do
  Lucid.div_ [class_ $ base [Tokens.bgMain, Tokens.fgMuted, "p-12", "text-center"]] $ do
    Lucid.p_ [class_ $ base [Tokens.textXl]] $
      case maybeQuery of
        Nothing -> "No users found."
        Just query -> Lucid.toHtml $ "No users found matching \"" <> query <> "\"."

formatMonthYear :: UTCTime -> String
formatMonthYear = formatTime defaultTimeLocale "%B %Y"

formatRelativeTime :: UTCTime -> UTCTime -> String
formatRelativeTime now time =
  let (year, month, _) = toGregorian (utctDay time)
      (currentYear, currentMonth, _) = toGregorian (utctDay now)
      totalMonths = (currentYear - year) * 12 + fromIntegral (currentMonth - month)
      years = totalMonths `div` 12
      months = totalMonths `mod` 12
   in case (years, months) of
        (0, 0) -> "This month"
        (0, 1) -> "1 month"
        (0, m) -> show m <> " months"
        (1, 0) -> "1 year"
        (y, 0) -> show y <> " years"
        (1, m) -> "1 year, " <> show m <> " months"
        (y, m) -> show y <> " years, " <> show m <> " months"
