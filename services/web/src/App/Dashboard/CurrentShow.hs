-- | Resolve the current show of the dashboard for a user.
module App.Dashboard.CurrentShow
  ( resolveCurrentShow,
  )
where

--------------------------------------------------------------------------------

import App.Auth.ShowGate (ManagedShow, managedShow, managedShowsStatement)
import App.Dashboard.ShowContext (lookupCurrentShowSlug, pickCurrentShow, selectorShows)
import App.Monad (AppM)
import Control.Applicative ((<|>))
import Data.List (find)
import Domain.Types.Cookie (Cookie)
import Effects.Database.Execute (execQuery)
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Log qualified

--------------------------------------------------------------------------------

-- | The shows that a user may manage. A failed query gives an empty list and
-- an attention log line.
fetchManagedShows :: UserMetadata.Model -> AppM [ManagedShow]
fetchManagedShows userMetadata =
  execQuery (managedShowsStatement userMetadata) >>= \case
    Left err -> do
      Log.logAttention "Failed to fetch the dashboard shows" (show err)
      pure []
    Right managedShows -> pure managedShows

-- | Find the current show from the cookie and the shows of the user.
--
-- The cookie can name any show that the user may manage. Staff and admins
-- can open a show that is not in their selector list, and that page writes
-- the cookie. With no such show, the current show is the first show of the
-- selector list (see 'selectorShows').
resolveCurrentShow :: Maybe Cookie -> UserMetadata.Model -> AppM (Maybe Shows.Model)
resolveCurrentShow mCookie userMetadata = do
  managedShows <- fetchManagedShows userMetadata
  let named = do
        slug <- mCookie >>= lookupCurrentShowSlug
        find (\showModel -> showModel.slug == slug) (map managedShow managedShows)
      userShows = selectorShows userMetadata.mUserRole managedShows
  pure $ named <|> pickCurrentShow Nothing userShows
