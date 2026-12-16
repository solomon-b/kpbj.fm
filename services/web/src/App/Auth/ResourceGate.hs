{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A role gate that also checks one resource in the path.
--
-- 'Servant.Auth.Roles.RequireRole' proves the role of the user. Some routes
-- need one more check, which depends on a path segment. An example is "the
-- user may manage the show with this slug". 'RequireRoleFor' captures the
-- segment, proves the role, and then runs a 'ResourceHandler' from the
-- Servant context. The handler of the route receives the 'Satisfies' and the
-- resource that the check returned.
--
-- @
-- type Route =
--   "shows" :> RequireRoleFor "cookie-auth" 'Host "show_slug" Slug AuthorizedShow :> "episodes"
--     :> Get '[HTML] (Html ())
--
-- handler :: Satisfies 'Host RoleAuth -> AuthorizedShow -> AppM (Html ())
-- @
--
-- This module imports nothing from KPBJ. It is written to move into
-- @servant-auth-roles@ with no change.
module App.Auth.ResourceGate
  ( RequireRoleFor,
    ResourceHandler (..),
    ResourceResult (..),
  )
where

--------------------------------------------------------------------------------

import Control.Monad.IO.Class (liftIO)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Singletons (SingI (..), SingKind, fromSing, withSingI)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Typeable (Typeable, typeRep)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Network.Wai (Request)
import Servant.API (Capture, FromHttpApiData, parseUrlPiece, type (:>))
import Servant.API.Experimental.Auth (AuthProtect)
import Servant.Auth.Roles (ActualK, Decidable (..), RejectionHandler (..), Satisfies (..), SomeRole (..))
import Servant.Links (HasLink (..))
import Servant.Server
  ( DefaultErrorFormatters,
    ErrorFormatters,
    Handler,
    HasContextEntry (..),
    HasServer (..),
    ServerError,
    notFoundErrorFormatter,
    urlParseErrorFormatter,
    type (.++),
  )
import Servant.Server.Experimental.Auth (AuthHandler, AuthServerData, unAuthHandler)
import Servant.Server.Internal.Delayed (addAuthCheck)
import Servant.Server.Internal.DelayedIO (DelayedIO, delayedFail, delayedFailFatal, withRequest)
import Servant.Server.Internal.ErrorFormatter (mkContextWithErrorFormatter)
import Servant.Server.Internal.Handler (runHandler)
import Servant.Server.Internal.Router (CaptureHint (..), Router' (..), runRouterEnv)

--------------------------------------------------------------------------------

-- | Authenticate, require that the role of the user satisfies @req@, capture
-- the path segment @sym@ as a @captured@, and check it with the
-- 'ResourceHandler' from the context.
--
-- The checks run in the auth block of the route, as the check of
-- 'Servant.Auth.Roles.RequireRole' does. Thus they run after the method check,
-- and one time for each request.
--
-- A failure of one of these checks means that this route does not apply to
-- the request. It is not fatal, so @(:\<|>)@ alternatives are still tried:
--
-- * a role that does not satisfy @req@
-- * a segment that does not parse
-- * a 'Refused' from the 'ResourceHandler'
--
-- Thus a later route with the same path can serve a user or a resource that
-- this gate refuses. A failure of the 'AuthHandler' and a 'CheckFailed' from
-- the 'ResourceHandler' are fatal, because they do not show that the route
-- does not apply.
--
-- When every alternative fails, servant sends the error with the highest
-- rank, and it ranks a 404 below every other error. So a 'Refused' with a
-- 404 loses to the 405 of a route with the same path and another method.
data RequireRoleFor (tag :: Symbol) (req :: kr) (sym :: Symbol) (captured :: Type) (resource :: Type)

-- | The check of a resource, as an entry in the Servant context.
--
-- It receives the request, the proof of the role, and the captured value. It
-- returns a 'ResourceResult'.
--
-- @kr@ is the kind of the requirement. One entry serves the gates of every
-- requirement of that kind, as a 'RejectionHandler' does. The types
-- @captured@ and @resource@ select the entry, so an API can have a gate for
-- each of several resources.
type ResourceHandler :: forall ka. Type -> (ka -> Type) -> Type -> Type -> Type
newtype ResourceHandler kr authF captured resource = ResourceHandler
  { runResourceHandler ::
      forall (req :: kr).
      Request ->
      Satisfies req authF ->
      captured ->
      IO (ResourceResult resource)
  }

-- | The result of a 'ResourceHandler'.
data ResourceResult resource
  = -- | The user may have the resource. The route applies.
    Granted resource
  | -- | The user may not have the resource. The route does not apply, and
    -- the router tries the next alternative. The error is the response when
    -- no alternative applies.
    Refused ServerError
  | -- | The check could not decide. The error is the response, and the
    -- router tries no other alternative.
    CheckFailed ServerError

-- | The role-indexed auth type inside the existential type. This is a copy of
-- a type family that @servant-auth-roles@ does not export.
type family AuthFOf (ka :: Type) (e :: Type) :: ka -> Type where
  AuthFOf ka (SomeRole (f :: ka -> Type)) = f

instance
  forall kr (tag :: Symbol) (req :: kr) (sym :: Symbol) captured resource (authF :: ActualK req -> Type) api context.
  ( HasServer api context,
    KnownSymbol sym,
    FromHttpApiData captured,
    Typeable captured,
    AuthServerData (AuthProtect tag) ~ SomeRole authF,
    Decidable req,
    SingI req,
    SingKind kr,
    HasContextEntry context (AuthHandler Request (SomeRole authF)),
    HasContextEntry context (RejectionHandler kr authF),
    HasContextEntry context (ResourceHandler kr authF captured resource),
    HasContextEntry (context .++ DefaultErrorFormatters) ErrorFormatters
  ) =>
  HasServer (RequireRoleFor tag req sym captured resource :> api) context
  where
  type
    ServerT (RequireRoleFor tag req sym captured resource :> api) m =
      Satisfies req (AuthFOf (ActualK req) (AuthServerData (AuthProtect tag))) -> resource -> ServerT api m

  hoistServerWithContext _ pc nt s auth resource =
    hoistServerWithContext (Proxy @api) pc nt (s auth resource)

  -- Servant gives a captured value only to the capture block, which runs
  -- before the method check. A 'RawRouter' receives the segment as a plain
  -- value. So the route below the gate is built for each request, with an
  -- auth check that holds the segment.
  route _ context subserver =
    CaptureRouter [hint] $ RawRouter $ \(segment, env) ->
      runRouterEnv
        (notFoundErrorFormatter formatters)
        (route (Proxy @api) context (fmap uncurry subserver `addAuthCheck` withRequest (gate segment)))
        env
    where
      hint :: CaptureHint
      hint = CaptureHint (Text.pack (symbolVal (Proxy @sym))) (typeRep (Proxy @captured))

      formatters :: ErrorFormatters
      formatters = getContextEntry (mkContextWithErrorFormatter context)

      authHandler' :: Request -> Handler (SomeRole authF)
      authHandler' = unAuthHandler (getContextEntry context)

      rejectionHandler :: RejectionHandler kr authF
      rejectionHandler = getContextEntry context

      resourceHandler :: ResourceHandler kr authF captured resource
      resourceHandler = getContextEntry context

      gate :: Text -> Request -> DelayedIO (Satisfies req authF, resource)
      gate segment rq = do
        eResult <- liftIO $ runHandler (authHandler' rq)
        case eResult of
          Left err -> delayedFailFatal err
          Right someRole@(SomeRole sr authR) ->
            case decideRole (sing @req) sr of
              Nothing ->
                liftIO (runRejectionHandler rejectionHandler rq (fromSing (sing @req)) someRole)
                  >>= delayedFail
              Just proof -> do
                let auth = withSingI sr (Satisfies proof authR)
                captured <- case parseUrlPiece segment of
                  Left err -> delayedFail (urlParseErrorFormatter formatters (typeRep (Proxy @captured)) rq (Text.unpack err))
                  Right value -> pure value
                liftIO (runResourceHandler resourceHandler rq auth captured) >>= \case
                  Granted resource -> pure (auth, resource)
                  Refused err -> delayedFail err
                  CheckFailed err -> delayedFailFatal err

-- | A link to a gated route takes the captured value, as a link through a
-- 'Capture' does. The gate adds nothing else to the path.
instance (HasLink (Capture sym captured :> api)) => HasLink (RequireRoleFor tag req sym captured resource :> api) where
  type MkLink (RequireRoleFor tag req sym captured resource :> api) a = MkLink (Capture sym captured :> api) a

  toLink toA _ = toLink toA (Proxy @(Capture sym captured :> api))
