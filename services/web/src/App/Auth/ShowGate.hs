{-# LANGUAGE KindSignatures #-}

-- | The gate of the dashboard routes of one show.
--
-- A show route puts 'ShowGate' in its path in place of the slug capture and
-- the role gate:
--
-- @
-- type Route =
--   "dashboard" :> "shows" :> ShowGate 'Host :> "episodes"
--     :> Servant.Get '[HTML] (Lucid.Html ())
--
-- handler :: Satisfies 'UserMetadata.Host RoleAuth -> AuthorizedShow -> AppM (Lucid.Html ())
-- @
--
-- The gate checks that the user may manage the show, before the handler
-- runs. 'App.Auth.Roles.showResourceHandler' is the check. It loads the shows
-- that the user may manage with one query ('managedShowsStatement'), and it
-- finds the slug in them ('authorizeManagedShow').
--
-- This module imports nothing from @API@, because the @Route@ modules import
-- it.
module App.Auth.ShowGate
  ( ShowGate,

    -- * The shows that a user may manage
    ManagedShow,
    managedShow,
    managedIsHost,
    managedShowsStatement,

    -- * The show of the request
    AuthorizedShow,
    authorizeManagedShow,
    getAuthorizedShow,
    getManagedShows,

    -- * Tests only
    unsafeAuthorizedShow,
  )
where

--------------------------------------------------------------------------------

import App.Auth.ResourceGate (RequireRoleFor)
import Data.List (find)
import Data.Text.Display (Display (..))
import Domain.Types.Slug (Slug)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata (UserRole)
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Statement qualified as Hasql

--------------------------------------------------------------------------------

-- | Require the role @req@, capture the @show_slug@ segment, and give the
-- handler the 'AuthorizedShow' of that slug.
type ShowGate (req :: UserRole) = RequireRoleFor "cookie-auth" req "show_slug" Slug AuthorizedShow

-- | One of the shows that a user may manage.
--
-- The constructor is not exported. Only 'managedShowsStatement' makes one,
-- so each one comes from the database.
data ManagedShow = ManagedShow Shows.Model Bool

-- | For the query log of 'Effects.Database.Execute.execQuery'.
instance Display ManagedShow where
  displayBuilder = displayBuilder . managedShow

-- | The show.
managedShow :: ManagedShow -> Shows.Model
managedShow (ManagedShow showModel _) = showModel

-- | True when the user has an active host assignment for the show.
managedIsHost :: ManagedShow -> Bool
managedIsHost (ManagedShow _ isHost) = isHost

-- | Load the shows that a user may manage, in title order.
--
-- Staff and Admin may manage every show. Every other user may manage the
-- shows that they host. The list has no soft-deleted show.
--
-- The statement reads the stored role. A gate above @'User@ already refuses
-- a suspended user.
managedShowsStatement :: UserMetadata.Model -> Hasql.Statement () [ManagedShow]
managedShowsStatement metadata
  | UserMetadata.isStaffOrHigher metadata.mUserRole =
      map (uncurry ManagedShow) <$> Shows.getShowsWithHostFlag metadata.mUserId
  | otherwise =
      map (`ManagedShow` True) <$> Shows.getShowsForUser metadata.mUserId

-- | The show of the request, which the user may manage, and all the shows
-- that the user may manage.
--
-- A handler gets one only from a 'ShowGate'. Thus a show route that does not
-- check the show does not compile.
--
-- The type has no record field, because a record update makes a new value
-- without the constructor.
data AuthorizedShow = AuthorizedShow Shows.Model [ManagedShow]

-- | Find the show of a slug in the shows that the user may manage.
--
-- This is the only way to make an 'AuthorizedShow' outside the tests.
authorizeManagedShow :: [ManagedShow] -> Slug -> Maybe AuthorizedShow
authorizeManagedShow managedShows showSlug =
  (`AuthorizedShow` managedShows)
    <$> find (\showModel -> showModel.slug == showSlug) (map managedShow managedShows)

-- | The show that the gate checked.
getAuthorizedShow :: AuthorizedShow -> Shows.Model
getAuthorizedShow (AuthorizedShow showModel _) = showModel

-- | The shows that the user may manage, which the gate loaded for the check.
-- The dashboard frame reads the options of the show selector from them, so it
-- runs no query.
getManagedShows :: AuthorizedShow -> [ManagedShow]
getManagedShows (AuthorizedShow _ managedShows) = managedShows

-- | Make an 'AuthorizedShow' with no check and no other shows.
--
-- Only tests may call this. A test calls an action with a show from its
-- fixtures.
unsafeAuthorizedShow :: Shows.Model -> AuthorizedShow
unsafeAuthorizedShow showModel = AuthorizedShow showModel []
