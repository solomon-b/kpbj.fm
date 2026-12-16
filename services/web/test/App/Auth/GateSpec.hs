{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

-- | Routing tests for the role gate of "App.Auth.Roles".
--
-- Each test serves a small API with an @'Admin@ gate and a @'Staff@ gate,
-- with the real auth handler and the real rejection handler in the Servant
-- context. It sends one request with a real session from the test database.
-- The request is an HTMX request, a page load, or a @fetch@ call.
module App.Auth.GateSpec (spec) where

--------------------------------------------------------------------------------

import API.Links (apiLinks, dashboardLinks, rootLink, userLinks)
import API.Types (DashboardRoutes (..), Routes (..), UserRoutes (..))
import App.Auth (sessionCookieName)
import App.Auth.ResourceGate (RequireRoleFor, ResourceHandler (..), ResourceResult (..))
import App.Auth.Roles (RequireRole, RoleAuth, Satisfies (..), roleAuthHandler, roleRejectionHandler, showResourceHandler)
import App.Auth.ShowGate (ShowGate, getAuthorizedShow, getManagedShows)
import App.Config (Environment (..))
import App.Dashboard.ShowContext (selectorShows)
import Component.Banner (BannerType (..))
import Component.Flash (FlashMessage (..), flashCookie)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Display (display)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (NominalDiffTime, addUTCTime, getCurrentTime)
import Domain.Types.Slug (Slug (..))
import Effects.Database.Tables.ServerSessions qualified as ServerSessions
import Effects.Database.Tables.Shows qualified as Shows
import Effects.Database.Tables.User qualified as User
import Effects.Database.Tables.UserMetadata qualified as UserMetadata
import Hasql.Interpolate (getOneRow, interp, sql)
import Hasql.Pool qualified as HSQL
import Hasql.Statement qualified as Hasql
import Hasql.Transaction qualified as TRX
import Hasql.Transaction.Sessions qualified as TRX
import Network.HTTP.Types (Header, Method, statusCode)
import Network.Wai qualified as Wai
import Network.Wai.Test (SResponse (..), defaultRequest, request, runSession, setPath)
import Servant (Context (..), (:<|>) (..), (:>))
import Servant qualified
import Test.Database.Helpers (addTestShowHost, insertTestShowWithSchedule)
import Test.Database.Monad (TestDBConfig (..), noOpLoggerEnv, withTestDB)
import Test.Handler.Fixtures (defaultScheduleInsert, expectSetupRight, mkUserInsert, setupUserModels)
import Test.Handler.Monad (acquireTestPool)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy, shouldThrow)

--------------------------------------------------------------------------------

spec :: Spec
spec =
  withTestDB $
    describe "App.Auth.Gate" $ do
      it "sends a request with no cookie to the login page" test_noCookie
      it "sends a request with no session cookie to the login page" test_noSessionCookie
      it "sends an expired session to the login page" test_expiredSession
      it "sends a User to the home page" test_user
      it "sends a Host to the dashboard" test_host
      it "sends a Staff user to the dashboard" test_staff
      it "sends a suspended Admin to the dashboard" test_suspendedAdmin
      it "sends a suspended Host to the dashboard" test_suspendedHost
      it "sends a suspended User to the home page" test_suspendedUser
      it "answers a user with no metadata row with a 500" test_noMetadata
      it "lets a database error through as a 500 exception" test_databaseError
      it "lets an Admin through" test_admin
      it "lets a Staff user through a Staff gate" test_staffGateStaff
      it "lets an Admin through a Staff gate" test_staffGateAdmin
      it "sends a Host on a Staff gate to the dashboard" test_staffGateHost
      it "lets a User through a User gate" test_userGateUser
      it "sends a page load with no cookie to the login page" test_browserNoCookie
      it "sends a page load by a Host to the dashboard" test_browserHost
      it "answers a fetch with no cookie with a 401" test_fetchNoCookie
      it "answers a fetch with an expired session with a 401" test_fetchExpiredSession
      it "answers a fetch by a Host with a 403" test_fetchHost
      it "answers a fetch by a suspended Admin with a 403" test_fetchSuspendedAdmin
      it "lets a fetch by an Admin through" test_fetchAdmin
      it "lets the host of a show through the show gate" test_showGateHost
      it "sends a host of another show to the dashboard" test_showGateOtherHost
      it "lets a Staff user who hosts no show through the show gate" test_showGateStaff
      it "sends a Staff request for an unknown slug to the home page" test_showGateUnknownSlug
      it "sends a Host request for an unknown slug to the dashboard" test_showGateHostUnknownSlug
      it "refuses a suspended host of the show at the role check" test_showGateSuspendedHost
      it "sends a request with no cookie for a show to the login page" test_showGateNoCookie
      it "answers a fetch by a host of another show with a 403" test_showGateFetchOtherHost
      it "answers a Staff fetch for an unknown slug with the 405 of the other route" test_showGateFetchUnknownSlug
      it "selects the route of the method below the show gate" test_showGatePost
      it "answers a method with no route with a 405 before the show check" test_showGateWrongMethod
      it "gives a Host the hosted shows for the selector" test_selectorHost
      it "gives Staff the hosted shows for the selector" test_selectorStaff
      it "gives an Admin the active shows for the selector" test_selectorAdmin
      it "serves the gated route for a resource that the check grants" test_resultGranted
      it "tries the next route for a resource that the check refuses" test_resultRefused
      it "answers a check that failed with its error, and tries no other route" test_resultCheckFailed

--------------------------------------------------------------------------------
-- Tests

test_noCookie :: TestDBConfig -> IO ()
test_noCookie cfg = withPool cfg $ \pool -> do
  response <- probe pool []
  shouldBeRedirect response loginUrl loginFlash

test_noSessionCookie :: TestDBConfig -> IO ()
test_noSessionCookie cfg = withPool cfg $ \pool -> do
  response <- probe pool [("Cookie", "_flash=x")]
  shouldBeRedirect response loginUrl loginFlash

test_expiredSession :: TestDBConfig -> IO ()
test_expiredSession cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-expired" UserMetadata.Admin NotSuspended (-3600)
  response <- probe pool [cookie]
  shouldBeRedirect response loginUrl loginFlash

test_user :: TestDBConfig -> IO ()
test_user cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-user" UserMetadata.User NotSuspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink apiLinks.rootGet) (deniedFlash "You need Admin permissions to do this.")

test_host :: TestDBConfig -> IO ()
test_host cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-host" UserMetadata.Host NotSuspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You need Admin permissions to do this.")

test_suspendedAdmin :: TestDBConfig -> IO ()
test_suspendedAdmin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-suspended-admin" UserMetadata.Admin Suspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "Your account is suspended.")

test_staff :: TestDBConfig -> IO ()
test_staff cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-staff" UserMetadata.Staff NotSuspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You need Admin permissions to do this.")

-- | The target comes from the stored role, so a suspended Host still goes to
-- the dashboard.
test_suspendedHost :: TestDBConfig -> IO ()
test_suspendedHost cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-suspended-host" UserMetadata.Host Suspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "Your account is suspended.")

test_suspendedUser :: TestDBConfig -> IO ()
test_suspendedUser cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-suspended-user" UserMetadata.User Suspended 3600
  response <- probe pool [cookie]
  shouldBeRedirect response (rootLink apiLinks.rootGet) (deniedFlash "Your account is suspended.")

-- | Every user has a metadata row, so a missing row is a data fault and not
-- an auth failure.
test_noMetadata :: TestDBConfig -> IO ()
test_noMetadata cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-no-metadata" UserMetadata.Admin NoMetadata 3600
  response <- probe pool [cookie]
  shouldBeStatus response 500

-- | @authHandlerFor@ raises a session query error as an exception, not as a
-- 'Servant.ServerError' value. It passes the login redirect, and Warp answers
-- it with a 500.
test_databaseError :: TestDBConfig -> IO ()
test_databaseError cfg =
  withPool cfg {testDBConfigPort = "1"} $ \pool ->
    probe pool [("Cookie", sessionCookieName Development <> "=00000000-0000-0000-0000-000000000000")]
      `shouldThrow` (\e -> Servant.errHTTPCode e == 500)

test_admin :: TestDBConfig -> IO ()
test_admin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-admin" UserMetadata.Admin NotSuspended 3600
  response <- probe pool [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "Admin"

test_staffGateStaff :: TestDBConfig -> IO ()
test_staffGateStaff cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-staff-gate-staff" UserMetadata.Staff NotSuspended 3600
  response <- staffProbe pool [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "Staff"

-- | A gate admits every role above the one it requires.
test_staffGateAdmin :: TestDBConfig -> IO ()
test_staffGateAdmin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-staff-gate-admin" UserMetadata.Admin NotSuspended 3600
  response <- staffProbe pool [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "Admin"

test_staffGateHost :: TestDBConfig -> IO ()
test_staffGateHost cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-staff-gate-host" UserMetadata.Host NotSuspended 3600
  response <- staffProbe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You need Staff permissions to do this.")

-- | Profile edit has a @'User@ gate, so a plain User may edit their profile.
test_userGateUser :: TestDBConfig -> IO ()
test_userGateUser cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-user-gate-user" UserMetadata.User NotSuspended 3600
  response <- userProbe pool [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "User"

test_browserNoCookie :: TestDBConfig -> IO ()
test_browserNoCookie cfg = withPool cfg $ \pool -> do
  response <- browserProbe pool []
  shouldBeRedirect response loginUrl loginFlash

test_browserHost :: TestDBConfig -> IO ()
test_browserHost cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-browser-host" UserMetadata.Host NotSuspended 3600
  response <- browserProbe pool [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You need Admin permissions to do this.")

test_fetchNoCookie :: TestDBConfig -> IO ()
test_fetchNoCookie cfg = withPool cfg $ \pool -> do
  response <- fetchProbe pool []
  shouldBeStatus response 401

test_fetchExpiredSession :: TestDBConfig -> IO ()
test_fetchExpiredSession cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-fetch-expired" UserMetadata.Admin NotSuspended (-3600)
  response <- fetchProbe pool [cookie]
  shouldBeStatus response 401

test_fetchHost :: TestDBConfig -> IO ()
test_fetchHost cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-fetch-host" UserMetadata.Host NotSuspended 3600
  response <- fetchProbe pool [cookie]
  shouldBeStatus response 403

test_fetchSuspendedAdmin :: TestDBConfig -> IO ()
test_fetchSuspendedAdmin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-fetch-suspended-admin" UserMetadata.Admin Suspended 3600
  response <- fetchProbe pool [cookie]
  shouldBeStatus response 403

test_fetchAdmin :: TestDBConfig -> IO ()
test_fetchAdmin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-fetch-admin" UserMetadata.Admin NotSuspended 3600
  response <- fetchProbe pool [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "Admin"

test_showGateHost :: TestDBConfig -> IO ()
test_showGateHost cfg = withPool cfg $ \pool -> do
  (userId, cookie) <- userWithSessionId pool "gate-show-host" UserMetadata.Host NotSuspended 3600
  showId <- insertShow pool "gate-show-host"
  addHost pool showId userId
  response <- showProbe pool "gate-show-host" [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "gate-show-host"

test_showGateOtherHost :: TestDBConfig -> IO ()
test_showGateOtherHost cfg = withPool cfg $ \pool -> do
  cookie <- hostOfAnotherShow pool "gate-show-other"
  response <- showProbe pool "gate-show-other" [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You don't have permission to access this show.")

-- | Staff and Admin may manage every show, with no @show_hosts@ row.
test_showGateStaff :: TestDBConfig -> IO ()
test_showGateStaff cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-show-staff" UserMetadata.Staff NotSuspended 3600
  void $ insertShow pool "gate-show-staff"
  response <- showProbe pool "gate-show-staff" [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "gate-show-staff"

-- | Staff may manage every show, so a slug that is not in their shows has no
-- show.
test_showGateUnknownSlug :: TestDBConfig -> IO ()
test_showGateUnknownSlug cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-show-missing" UserMetadata.Staff NotSuspended 3600
  response <- showProbe pool "gate-show-missing" [cookie]
  shouldBeRedirect response (rootLink apiLinks.rootGet) (FlashMessage Error "Not Found" "Show not found.")

-- | The shows of a Host do not tell if a slug has no show or a show of
-- another host. Both get the same answer.
test_showGateHostUnknownSlug :: TestDBConfig -> IO ()
test_showGateHostUnknownSlug cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-show-host-missing" UserMetadata.Host NotSuspended 3600
  response <- showProbe pool "gate-show-host-missing" [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "You don't have permission to access this show.")

-- | A suspended host has the effective role User, so the role check of the
-- gate refuses them, also for a show that they host.
test_showGateSuspendedHost :: TestDBConfig -> IO ()
test_showGateSuspendedHost cfg = withPool cfg $ \pool -> do
  (userId, cookie) <- userWithSessionId pool "gate-show-suspended-host" UserMetadata.Host Suspended 3600
  showId <- insertShow pool "gate-show-suspended-host"
  addHost pool showId userId
  response <- showProbe pool "gate-show-suspended-host" [cookie]
  shouldBeRedirect response (rootLink dashboardLinks.home) (deniedFlash "Your account is suspended.")

test_showGateNoCookie :: TestDBConfig -> IO ()
test_showGateNoCookie cfg = withPool cfg $ \pool -> do
  void $ insertShow pool "gate-show-no-cookie"
  response <- showProbe pool "gate-show-no-cookie" []
  shouldBeRedirect response loginUrl loginFlash

test_showGateFetchOtherHost :: TestDBConfig -> IO ()
test_showGateFetchOtherHost cfg = withPool cfg $ \pool -> do
  cookie <- hostOfAnotherShow pool "gate-show-fetch-other"
  response <- showRequest pool "GET" "gate-show-fetch-other" [("Accept", "*/*"), cookie]
  shouldBeStatus response 403

-- | A refusal from the show check is not fatal, so the router tries the
-- @POST@ route, which fails its method check. Servant ranks the 404 of the
-- show check below that 405, and sends the 405.
test_showGateFetchUnknownSlug :: TestDBConfig -> IO ()
test_showGateFetchUnknownSlug cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-show-fetch-missing" UserMetadata.Staff NotSuspended 3600
  response <- showRequest pool "GET" "gate-show-fetch-missing" [("Accept", "*/*"), cookie]
  shouldBeStatus response 405

-- | Two routes have the same path below the gate. The @GET@ route fails its
-- method check, and the router then tries the @POST@ route.
test_showGatePost :: TestDBConfig -> IO ()
test_showGatePost cfg = withPool cfg $ \pool -> do
  (userId, cookie) <- userWithSessionId pool "gate-show-post" UserMetadata.Host NotSuspended 3600
  showId <- insertShow pool "gate-show-post"
  addHost pool showId userId
  response <- showRequest pool "POST" "gate-show-post" [htmxHeader, cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "posted gate-show-post"

-- | The checks of the gate run after the method check. Thus a user who may
-- not manage the show gets the 405, and the gate does not run.
test_showGateWrongMethod :: TestDBConfig -> IO ()
test_showGateWrongMethod cfg = withPool cfg $ \pool -> do
  cookie <- hostOfAnotherShow pool "gate-show-method"
  response <- showRequest pool "DELETE" "gate-show-method" [htmxHeader, cookie]
  shouldBeStatus response 405

test_selectorHost :: TestDBConfig -> IO ()
test_selectorHost cfg = withPool cfg $ \pool -> do
  (userId, cookie) <- userWithSessionId pool "gate-selector-host" UserMetadata.Host NotSuspended 3600
  hostedId <- insertShow pool "gate-selector-host-own"
  addHost pool hostedId userId
  void $ insertShow pool "gate-selector-host-other"
  slugs <- selectorProbe pool "gate-selector-host-own" [cookie]
  slugs `shouldBe` ["gate-selector-host-own"]

-- | Staff may manage every show, but the selector lists only the shows that
-- they host.
test_selectorStaff :: TestDBConfig -> IO ()
test_selectorStaff cfg = withPool cfg $ \pool -> do
  (userId, cookie) <- userWithSessionId pool "gate-selector-staff" UserMetadata.Staff NotSuspended 3600
  hostedId <- insertShow pool "gate-selector-staff-own"
  addHost pool hostedId userId
  void $ insertShow pool "gate-selector-staff-other"
  slugs <- selectorProbe pool "gate-selector-staff-other" [cookie]
  slugs `shouldBe` ["gate-selector-staff-own"]

-- | The selector of an Admin lists the active shows. An Admin may also
-- manage a show that is not active.
test_selectorAdmin :: TestDBConfig -> IO ()
test_selectorAdmin cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-selector-admin" UserMetadata.Admin NotSuspended 3600
  void $ insertShow pool "gate-selector-admin-active"
  void $ insertShowWithStatus pool "gate-selector-admin-inactive" Shows.Inactive
  slugs <- selectorProbe pool "gate-selector-admin-inactive" [cookie]
  slugs `shouldSatisfy` elem "gate-selector-admin-active"
  slugs `shouldSatisfy` notElem "gate-selector-admin-inactive"

test_resultGranted :: TestDBConfig -> IO ()
test_resultGranted cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-result-granted" UserMetadata.Host NotSuspended 3600
  response <- resultProbe pool "granted" [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "gated granted"

-- | A 'Refused' is not fatal. The second route has the same path and method
-- and no gate, and it serves the request.
test_resultRefused :: TestDBConfig -> IO ()
test_resultRefused cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-result-refused" UserMetadata.Host NotSuspended 3600
  response <- resultProbe pool "refused" [cookie]
  statusCode (simpleStatus response) `shouldBe` 200
  simpleBody response `shouldBe` "open refused"

-- | A 'CheckFailed' is fatal. The second route would serve the request, and
-- the router does not try it.
test_resultCheckFailed :: TestDBConfig -> IO ()
test_resultCheckFailed cfg = withPool cfg $ \pool -> do
  cookie <- userWithSession pool "gate-result-failed" UserMetadata.Host NotSuspended 3600
  response <- resultProbe pool "failed" [cookie]
  shouldBeStatus response 500

--------------------------------------------------------------------------------
-- The probe API

-- | One route behind an @'Admin@ gate, one behind a @'Staff@ gate, and one
-- behind a @'User@ gate. Each answers with the stored role of the user.
type ProbeAPI =
  RequireRole "cookie-auth" 'UserMetadata.Admin :> "probe" :> Servant.Get '[Servant.PlainText] Text
    :<|> RequireRole "cookie-auth" 'UserMetadata.Staff :> "staff-probe" :> Servant.Get '[Servant.PlainText] Text
    :<|> RequireRole "cookie-auth" 'UserMetadata.User :> "user-probe" :> Servant.Get '[Servant.PlainText] Text

probeServer :: Servant.Server ProbeAPI
probeServer =
  (\(Satisfies _ auth) -> storedRole auth)
    :<|> (\(Satisfies _ auth) -> storedRole auth)
    :<|> (\(Satisfies _ auth) -> storedRole auth)

storedRole :: RoleAuth r -> Servant.Handler Text
storedRole auth = pure (display auth.raMetadata.mUserRole)

-- | Send @GET /probe@ as an HTMX request with the given headers, through the
-- real @'Admin@ gate.
probe :: HSQL.Pool -> [Header] -> IO SResponse
probe pool headers = probePath pool "/probe" (htmxHeader : headers)

-- | Send @GET /staff-probe@ as an HTMX request with the given headers, through
-- the real @'Staff@ gate.
staffProbe :: HSQL.Pool -> [Header] -> IO SResponse
staffProbe pool headers = probePath pool "/staff-probe" (htmxHeader : headers)

-- | Send @GET /user-probe@ as an HTMX request with the given headers, through
-- the real @'User@ gate.
userProbe :: HSQL.Pool -> [Header] -> IO SResponse
userProbe pool headers = probePath pool "/user-probe" (htmxHeader : headers)

-- | Send @GET /probe@ as a @fetch@ call with the default headers of the
-- browser, through the real @'Admin@ gate.
fetchProbe :: HSQL.Pool -> [Header] -> IO SResponse
fetchProbe pool headers = probePath pool "/probe" (("Accept", "*/*") : headers)

-- | Send @GET /probe@ as a page load in a browser, through the real @'Admin@
-- gate.
browserProbe :: HSQL.Pool -> [Header] -> IO SResponse
browserProbe pool headers = probePath pool "/probe" (("Accept", "text/html,application/xhtml+xml,*/*;q=0.8") : headers)

htmxHeader :: Header
htmxHeader = ("HX-Request", "true")

probePath :: HSQL.Pool -> ByteString -> [Header] -> IO SResponse
probePath pool path headers =
  runSession (request (setPath defaultRequest path) {Wai.requestHeaders = headers}) app
  where
    app =
      Servant.serveWithContext
        (Servant.Proxy @ProbeAPI)
        ( roleAuthHandler noOpLoggerEnv pool Development
            :. roleRejectionHandler noOpLoggerEnv
            :. Servant.EmptyContext
        )
        probeServer

-- | Two routes with the same path behind a @'Host@ 'ShowGate'. Each answers
-- with the slug of the show that the gate checked.
type ShowProbeAPI =
  "show" :> ShowGate 'UserMetadata.Host :> "probe" :> Servant.Get '[Servant.PlainText] Text
    :<|> "show" :> ShowGate 'UserMetadata.Host :> "probe" :> Servant.Post '[Servant.PlainText] Text

showProbeServer :: Servant.Server ShowProbeAPI
showProbeServer =
  (\_ authorized -> pure (display (getAuthorizedShow authorized).slug))
    :<|> (\_ authorized -> pure ("posted " <> display (getAuthorizedShow authorized).slug))

-- | Send @GET /show/:slug/probe@ as an HTMX request with the given headers,
-- through the real show gate.
showProbe :: HSQL.Pool -> Text -> [Header] -> IO SResponse
showProbe pool slug headers = showRequest pool "GET" slug (htmxHeader : headers)

-- | Send a request to @/show/:slug/probe@ with the given method and headers,
-- through the real show gate.
showRequest :: HSQL.Pool -> Method -> Text -> [Header] -> IO SResponse
showRequest pool method slug headers =
  runSession
    ( request
        (setPath defaultRequest ("/show/" <> encodeUtf8 slug <> "/probe"))
          { Wai.requestMethod = method,
            Wai.requestHeaders = headers
          }
    )
    app
  where
    app =
      Servant.serveWithContext
        (Servant.Proxy @ShowProbeAPI)
        ( roleAuthHandler noOpLoggerEnv pool Development
            :. roleRejectionHandler noOpLoggerEnv
            :. showResourceHandler noOpLoggerEnv pool
            :. Servant.EmptyContext
        )
        showProbeServer

-- | One route behind a @'Host@ 'ShowGate'. It answers with the slugs of the
-- selector shows of the user, one on each line.
type SelectorProbeAPI =
  "selector" :> ShowGate 'UserMetadata.Host :> Servant.Get '[Servant.PlainText] Text

-- | Send @GET /selector/:slug@ as an HTMX request with the given headers,
-- and return the slugs of the selector shows. The user must have access to
-- the show of the slug.
selectorProbe :: HSQL.Pool -> Text -> [Header] -> IO [Text]
selectorProbe pool slug headers = do
  response <- runSession (request (setPath defaultRequest ("/selector/" <> encodeUtf8 slug)) {Wai.requestHeaders = htmxHeader : headers}) app
  statusCode (simpleStatus response) `shouldBe` 200
  pure (Text.lines (decodeUtf8 (LBS.toStrict (simpleBody response))))
  where
    app =
      Servant.serveWithContext
        (Servant.Proxy @SelectorProbeAPI)
        ( roleAuthHandler noOpLoggerEnv pool Development
            :. roleRejectionHandler noOpLoggerEnv
            :. showResourceHandler noOpLoggerEnv pool
            :. Servant.EmptyContext
        )
        ( \(Satisfies _ auth) authorized ->
            pure (Text.unlines [display showModel.slug | showModel <- selectorShows auth.raMetadata.mUserRole (getManagedShows authorized)])
        )

-- | A gated route, and then a route with the same path and method and no
-- gate. The gate checks the word in the path with 'resultHandler'.
type ResultProbeAPI =
  "result" :> RequireRoleFor "cookie-auth" 'UserMetadata.Host "word" Text Text :> Servant.Get '[Servant.PlainText] Text
    :<|> "result" :> Servant.Capture "word" Text :> Servant.Get '[Servant.PlainText] Text

resultProbeServer :: Servant.Server ResultProbeAPI
resultProbeServer =
  (\_ word -> pure ("gated " <> word))
    :<|> (\word -> pure ("open " <> word))

-- | A check with one word for each 'ResourceResult'. It grants every other
-- word.
resultHandler :: ResourceHandler UserMetadata.UserRole RoleAuth Text Text
resultHandler = ResourceHandler $ \_ _ word ->
  pure $ case word of
    "refused" -> Refused Servant.err403
    "failed" -> CheckFailed Servant.err500
    _ -> Granted word

-- | Send @GET /result/:word@ as an HTMX request with the given headers.
resultProbe :: HSQL.Pool -> ByteString -> [Header] -> IO SResponse
resultProbe pool word headers =
  runSession (request (setPath defaultRequest ("/result/" <> word)) {Wai.requestHeaders = htmxHeader : headers}) app
  where
    app =
      Servant.serveWithContext
        (Servant.Proxy @ResultProbeAPI)
        ( roleAuthHandler noOpLoggerEnv pool Development
            :. roleRejectionHandler noOpLoggerEnv
            :. resultHandler
            :. Servant.EmptyContext
        )
        resultProbeServer

-- | Make a host of one show, and a second show with the given slug that they
-- do not host. Return the cookie header of the host.
hostOfAnotherShow :: HSQL.Pool -> Text -> IO Header
hostOfAnotherShow pool otherSlug = do
  (userId, cookie) <- userWithSessionId pool (otherSlug <> "-host") UserMetadata.Host NotSuspended 3600
  ownShowId <- insertShow pool (otherSlug <> "-own")
  addHost pool ownShowId userId
  void $ insertShow pool otherSlug
  pure cookie

--------------------------------------------------------------------------------
-- Helpers

-- | The state of the user that 'userWithSession' makes.
data Suspension = Suspended | NotSuspended | NoMetadata

withPool :: TestDBConfig -> (HSQL.Pool -> IO a) -> IO a
withPool cfg = bracket (acquireTestPool cfg) HSQL.release

-- | Make a user with a session that expires the given number of seconds from
-- now, and return the cookie header for that session.
userWithSession :: HSQL.Pool -> Text -> UserMetadata.UserRole -> Suspension -> NominalDiffTime -> IO Header
userWithSession pool emailPrefix role suspension expiresIn =
  snd <$> userWithSessionId pool emailPrefix role suspension expiresIn

-- | 'userWithSession', and also return the id of the user.
userWithSessionId :: HSQL.Pool -> Text -> UserMetadata.UserRole -> Suspension -> NominalDiffTime -> IO (User.Id, Header)
userWithSessionId pool emailPrefix role suspension expiresIn = do
  userInsert <- mkUserInsert emailPrefix role
  now <- getCurrentTime
  result <- HSQL.use pool $ TRX.transaction TRX.ReadCommitted TRX.Write $ do
    (user, _) <- setupUserModels userInsert
    case suspension of
      Suspended -> void $ TRX.statement () (UserMetadata.suspendUser user.mId "test suspension")
      NotSuspended -> pure ()
      NoMetadata -> TRX.statement () (deleteMetadata user.mId)
    getOneRow
      <$> TRX.statement
        ()
        ( ServerSessions.insertServerSession
            ServerSessions.ServerSessionInsert
              { ssiUserId = user.mId,
                ssiIpAddress = Nothing,
                ssiUserAgent = Nothing,
                ssiExpiresAt = addUTCTime expiresIn now
              }
        )
  session <- expectSetupRight result
  pure (session.mUserId, ("Cookie", sessionCookieName Development <> "=" <> encodeUtf8 (display session.mSessionId)))

-- | Make an active show with the given slug, and return its id.
insertShow :: HSQL.Pool -> Text -> IO Shows.Id
insertShow pool slug = insertShowWithStatus pool slug Shows.Active

-- | Make a show with the given slug and status, and return its id.
insertShowWithStatus :: HSQL.Pool -> Text -> Shows.Status -> IO Shows.Id
insertShowWithStatus pool slug status = do
  result <-
    HSQL.use pool $
      TRX.transaction TRX.ReadCommitted TRX.Write $
        fst <$> insertTestShowWithSchedule (Shows.Insert slug (Slug slug) Nothing Nothing status) defaultScheduleInsert
  expectSetupRight result

-- | Make the user a host of the show.
addHost :: HSQL.Pool -> Shows.Id -> User.Id -> IO ()
addHost pool showId userId =
  HSQL.use pool (TRX.transaction TRX.ReadCommitted TRX.Write (addTestShowHost showId userId))
    >>= expectSetupRight

deleteMetadata :: User.Id -> Hasql.Statement () ()
deleteMetadata userId = interp False [sql| DELETE FROM user_metadata WHERE user_id = #{userId} |]

shouldBeRedirect :: SResponse -> Text -> FlashMessage -> IO ()
shouldBeRedirect response url flash = do
  statusCode (simpleStatus response) `shouldBe` 200
  lookup "HX-Redirect" (simpleHeaders response) `shouldBe` Just (encodeUtf8 url)
  lookup "Set-Cookie" (simpleHeaders response) `shouldBe` Just (encodeUtf8 (flashCookie (Just flash)))

-- | A plain error status with no redirect and no flash.
shouldBeStatus :: SResponse -> Int -> IO ()
shouldBeStatus response code = do
  statusCode (simpleStatus response) `shouldBe` code
  lookup "HX-Redirect" (simpleHeaders response) `shouldBe` Nothing
  lookup "Set-Cookie" (simpleHeaders response) `shouldBe` Nothing

loginUrl :: Text
loginUrl = rootLink (userLinks.loginGet Nothing Nothing)

loginFlash :: FlashMessage
loginFlash = FlashMessage Error "Login Required" "Please log in to continue."

deniedFlash :: Text -> FlashMessage
deniedFlash = FlashMessage Error "Access Denied"
