# CLAUDE.md

## CRITICAL RULES

**NEVER read `.envrc.local`, `.env`, or any file containing secrets.** These contain credentials that should not be sent to external services.

**NEVER run `cabal clean` without explicit user approval.** Forces full rebuild which takes a very long time.

**If you encounter a contradiction or impossible situation, STOP and ask the user for guidance.** Do not make assumptions.

**NEVER add `Co-Authored-By` lines to commits or credit yourself in PRs.** You are a tool, not a collaborator.

**ALWAYS update `CHANGELOG.md` appropriately when making code changes.** Add an entry describing the change under the relevant section.

## Project Overview

KPBJ 95.9FM community radio station. Four services on a DigitalOcean VPS running NixOS:

- **Web Service** — Haskell/Servant app. Website, dashboard, playout API.
- **Liquidsoap** — Audio automation. Polls web API, streams to Icecast.
- **Icecast** — Streaming server. Serves listeners.
- **Webhook** — HTTP webhook receiver (`services/webhook/`). Handles the restart, stop, and start commands from the dashboard.

See [ARCHITECTURE.md](ARCHITECTURE.md) for system topology and CI/CD. See [README.md](README.md) for setup and deployment.

**Web Service Tech**: Haskell + Servant | Lucid2 + HTMX + Alpine.js | Rel8 + hasql-interpolate + PostgreSQL | Tailwind CSS | Nix

## Architecture

### HTML-Over-The-Wire
- HTMX swaps HTML fragments (no JSON API + SPA)
- `renderTemplate hxRequest mFlash mUserInfo content` returns full page or fragment based on `HX-Request` header
- `renderUnauthTemplate hxRequest mFlash content` for unauthenticated pages
- `renderDashboardTemplate hxRequest mFlash userMetadata showContext nav content` (in `App.Dashboard.Template`) for a dashboard page that puts nothing in the top bar. Pass `NoShow` for a page that is not about a show, and `forShow auth authorized` (`App.Dashboard.Template`) for a page about one show, where `authorized` is the `AuthorizedShow` from the show gate. `forShow` takes the options of the show selector from the shows that the gate loaded. Do not load shows for the top bar in a handler.
- `renderDashboardPage hxRequest mFlash userMetadata showContext nav page` for a dashboard page that puts a summary, filters, date navigation, or an action button in the top bar. The template of the page builds the `Page` with `Dashboard.page (Dashboard.TopBar leading trailing) body` (`App.Dashboard.Page`). The frame draws the top bar on every page, and adds the show selector and the "Back to Site" link. Do not build a part of the top bar in a handler. Build the two sides only from the parts in `Component.TopBar`.
- A dashboard list, table, or report has the full width. A dashboard form or detail page has a narrow column in the center (`Component.Column`). For a narrow page with nothing in the top bar, call `renderDashboardNarrowTemplate` in place of `renderDashboardTemplate`. For a narrow page that builds a `Page`, write `Dashboard.narrow $ Dashboard.page ...` in the template.
- `mFlash` is the flash message of the request. Every page route has the `ReadFlash` combinator (`App.Flash`), which gives the handler a `Maybe FlashMessage`. Pass it to the frame function. A full page renders it as a banner, and `Middleware.Flash` then deletes the `_flash` cookie.
- Persistent music player survives navigation

### HTMX Response Patterns

Three canonical shapes. Each pairs a return type, a `handle*Errors` wrapper from `App.Handler.Error`, and a success-path response.

**Pattern A — Redirect with flash** (POST success, navigate away).

Route returns redirect headers + `NoContent`:
```haskell
type Route =
  ... :> Servant.Post '[HTML]
        (Servant.Headers '[Servant.Header "HX-Redirect" Text, Servant.Header "Set-Cookie" Text] Servant.NoContent)
```

Handler uses `handleRedirectErrors` and emits the redirect URL + a flash cookie carrying a `FlashMessage`:
```haskell
handler (Satisfies _ auth) form =
  handleRedirectErrors "Action name" defaultLink $ do
    -- ... business logic, with auth.raUser and auth.raMetadata ...
    let targetUrl = [i|/#{Links.linkURI $ someLinks.somePage}|] :: Text
        flash = FlashMessage Success "Created" "Item created successfully."
    pure $
      Servant.addHeader targetUrl $
        Servant.addHeader (flashCookie (Just flash)) Servant.NoContent
```

The target page shows the flash. Its route reads the cookie with `ReadFlash`, and its frame renders the banner on the server. No JavaScript reads the cookie.

`handleRedirectErrors`'s second argument is a `Servant.Link` (not `Text`) used as the redirect target for a suspended user (`UserSuspended`). `NotAuthorized` redirects to the dashboard or the home page, by role. Validation errors fall through to an inline OOB error banner instead of redirecting. Imports: `Component.Flash (FlashMessage (..), flashCookie)`, `Component.Banner (BannerType (..))`, `App.Handler.Error (handleRedirectErrors)`.

**Pattern B — Row update with OOB banner** (update item in list, stay on page):
```haskell
pure $ do
  renderItemRow updatedItem
  renderBanner Success "Updated" "Item updated."
```
Wrap with `handleBannerErrors`. Return type is `AppM (Lucid.Html ())`.

**Pattern C — Row delete with OOB banner** (remove from list):
```haskell
pure $ do
  mempty  -- empty body; HTMX removes the target via hx-swap="outerHTML" (or "delete")
  renderBanner Success "Deleted" "Item deleted."
```
Wrap with `handleBannerErrors`. Return type is `AppM (Lucid.Html ())`.

`renderBanner` appends the banner to `#banner-container` with an out of band swap, so banners stack. The container floats over the page in the top right corner of the window, in both frames. All banner markup comes from `bannerItem` in `Component.Banner`. Do not write banner markup anywhere else, in Haskell or in JavaScript. In the browser, `window.showBanner(type, title, msg)` copies a hidden template that the frame renders with `bannerItem`.

**Errors**: don't construct error banners by hand. Use the `handle*Errors` wrappers and the `throw*` helpers in `App.Handler.Error` (`throwDatabaseError`, `throwNotFound`, `throwNotAuthorized`, …). Each wrapper renders the appropriate OOB error banner (Pattern B/C) or redirect-with-flash (Pattern A) automatically.

### Type-Safe Links (MANDATORY)

**NEVER hardcode URLs.** All internal links use Servant compile-time verification via `API.Links`.

```haskell
import API.Links (blogLinks)
import Servant.Links qualified as Links

-- Record dot syntax on link structures
blogGetUrl :: Links.URI
blogGetUrl = Links.linkURI $ blogLinks.list Nothing Nothing

-- For href attributes
Lucid.href_ [i|/#{blogGetUrl}|]

-- rootLink helper for Text URLs
import API.Links (rootLink, userLinks)
Lucid.href_ (rootLink $ userLinks.loginGet Nothing Nothing)
```

Available link structures: `apiLinks`, `blogLinks`, `eventsLinks`, `showsLinks`, `showBlogLinks`, `showEpisodesLinks`, `userLinks`, `dashboardLinks`, `dashboardShowsLinks`, `dashboardShowEpisodesLinks`, `dashboardShowBlogLinks`, `dashboardAdminLinks`, `dashboardStoreLinks`, `dashboardStoreProductsLinks`, `dashboardStoreSettingsLinks`, `dashboardStoreOrdersLinks`, `dashboardNotificationsLinks`, `storeLinks`, `storeApiLinks`, etc. See `API.Links` for the full list.

### Concrete AppM Monad

All handlers use `AppM` directly (no MTL constraints):
```haskell
handler :: Maybe Cookie -> Maybe HxRequest -> AppM (Lucid.Html ())
```

Key operations: `execQuery`, `Log.logInfo`, `asks`, `liftIO`

## Code Conventions

### Import Qualifiers (MANDATORY)

**Lucid - MUST qualify**: `import Lucid qualified` → `Lucid.div_`, `Lucid.class_`, etc.

**Lucid.HTMX - Unqualified**: `import Lucid.HTMX` → `hxGet_`, `hxPost_`, `hxTarget_`, etc.

**Lucid.Alpine - Unqualified**: `import Lucid.Alpine` → `xData_`, `xModel_`, `xShow_`, etc.

**External libraries - Qualify**: `import Servant.Links qualified as Links`

**Specific functions - Direct**: `import Data.String.Interpolate (i)`

### String Interpolation

Use `[i|...|]` quasi-quoter for all interpolation:
```haskell
Lucid.href_ [i|/#{blogPostUrl slug}|]
hxGet_ [i|/api/shows/#{showId}/episodes|]
```

### Haddock Comments

Put each parameter comment on its own `-- |` line above the parameter. Ormolu changes a `-- ^` comment after a parameter into this form.

```haskell
-- | Main description of function.
functionName ::
  -- | Parameter description
  User.Id ->
  -- | Another parameter
  Text ->
  AppM Result
```

### UI Components and Styling

**Where UI code lives.** The shared UI code is in `lib/kpbj-ui`. It has three layers: `Design` < `Component` < `Lucid.Form.Builder`. A layer imports only from the layers below it. `kpbj-ui` depends on no KPBJ package except `lucid-htmx-alpine` and `lucid-tailwind`. A component that only one page or one feature uses stays in `services/web/src/Component`.

**Use a component where one exists.** Do not hand-build a button, an input, a badge, a card, or a dialog.

- `Component.Button`: buttons, button links, labels, and toggles. Start from `Button.defaults` and add modifiers such as `Button.primary`, `Button.small`, `Button.toggle`, and `Button.with`. Build each look from the modifiers in the template. On a public page, the main action is `Button.accent & Button.large & Button.square`, and a secondary action is `Button.muted & Button.large & Button.square`. Put placement classes, such as `absolute`, in `Button.with`.
- `Component.Badge`: status pills.
- `Component.Card`: panels, such as a detail panel, an empty state, or the `TablePanel` around a list table.
- `Component.Modal`: dialogs.
- `Component.Field`, `Component.Input`, `Component.Choice`: the parts of a form field, the boxed controls, and the checkbox and radio controls.
- `Component.Table`: list and report tables.
- `Component.Banner`: flash and status banners (see HTMX Response Patterns).
- `Component.PageHeader`: the page title on mobile and tablet.
- `Component.InfiniteScroll`: lists that load more rows on scroll. A public list page calls `feed` for the full page and `feedItems` for the scroll response, with a `Pager` (`Component.Pager`) from `pager` in `App.Pagination`. The handler builds the `Page` (`Domain.Types.Page`) with `pageWindow` and `paginate`. An empty list is `emptyFeed`. A dashboard list calls `renderIndexTable` (`Component.Table`) with `itcPager = Just pager` for the full page, and `renderTableFragment` for the scroll response. The template exports `template` and `itemsFragment`, and the handler chooses between them with `isAppendRequest` (`App.Pagination`). A table that shows all of its rows on one page has `itcPager = Nothing`.
- `Component.TopBar`: the parts of the dashboard top bar. `summary` for counts and other summary text, `filters` with `search`, `select`, `checkbox`, and `date` for a filter form, `label` for strong text, `button` for a small secondary button, and `action` for the main action of the page. A filter form has no submit button. An action label is in Title Case, with the verb first and no symbol.
**Style with the `Design` DSL.** Write `class_ $ base [...]`, and add `tablet [...]` or `desktop [...]` for responsive classes. Use a `Design.Tokens` token when its output is exactly the class that you need. Add a token only for a design value (a color, a spacing, or a type size) that has no token and appears in 3 or more places. Layout classes such as `flex` get no token. Do not write a raw `Lucid.class_ "…"` with Tailwind classes. Semantic CSS class names such as `fb-*` and `eg-*` are the exception.

**Theme colors.** Theme colors come from CSS variables through the tokens. Do not use Tailwind palette colors such as `gray-*` or `red-*`. Do not use a `--theme-*` variable that the themes do not define. For a status tint, use the `color-mix` token, such as `Tokens.warningBg`. Do not put an opacity modifier on a `var()` color, such as `bg-[var(--theme-warning)]/10`, because Tailwind v3 writes no rule for it.

**Add a variant to a component.**

1. Add a constructor and its exact classes to the component.
2. Make sure that the component's `safelist` holds the new classes. It feeds `Component.Tailwind.safelist`, which both frames use. In Firefox, the Tailwind Play CDN writes no rule for a class that first appears in an HTMX swap.
3. Add a render test in `lib/kpbj-ui/test`.

**Form looks.** A public form uses the defaults, `fcFooterLook = PublicFooter` and `fcSectionLook = FlatSections`. A dashboard form sets `fcFooterLook = DashboardFooter` and `fcSectionLook = CardSections`. With `CardSections`, each section is a `Card.Detail`, and each run of fields outside a section shares one card. Custom HTML from `plain` gets no card, so give it `Card.Detail` when it is a block of its own.

**The public look.** Every change to the look of a public page needs the approval of the owner. The look of the dashboard can change.

## Handler Pattern

Each action lives in a directory with three files:

```
src/API/<Feature>/<Action>/<Method>/
  Route.hs      -- Route type definition
  Handler.hs    -- Handler function
  Templates.hs  -- Lucid templates (or Templates/Page.hs for pages with components)
```

**Route.hs**:
```haskell
type Route =
  "feature"
    :> Servant.Header "Cookie" Cookie
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())
```

**Handler.hs**:
```haskell
handler :: Maybe Cookie -> Maybe FlashMessage -> Maybe HxRequest -> AppM (Lucid.Html ())
handler cookie mFlash (foldHxReq -> hxRequest) = do
  mUserInfo <- fmap snd <$> getUserInfo cookie
  renderTemplate hxRequest mFlash mUserInfo pageTemplate
```

A public page reads the optional user with `getUserInfo`, as above. A route that needs a role puts a gate in place of the `Cookie` header (see Role System).

## Database

### Tables
- **Users**: `users`, `server_sessions`, `user_metadata`, `host_details`, `email_verification_tokens`, `password_reset_tokens`
- **Shows**: `shows`, `show_hosts`, `show_tags`, `schedule_templates`, `schedule_template_validity`, `episodes`, `episode_tracks`, `episode_tags`
- **Blog**: `blog_posts`, `blog_tags`, `show_blog_posts`, `show_blog_tags`
- **Events**: `events`
- **Uploads**: `staged_uploads`, `ephemeral_uploads`
- **Content**: `site_pages`, `site_page_revisions`, `station_ids`
- **Notifications**: `notifications`, `notification_recipients`
- **Streaming**: `playback_history`, `break_items`
- **Store**: `products`, `product_images`, `product_option_types`, `product_option_values`, `product_variants`, `product_variant_options`, `orders`, `order_items`, `store_settings`

The `products_with_inventory` view replaces product-level inventory with the sum of active variant inventories when variants exist. All product read queries use this view.

### Access Pattern

Module: `Effects.Database.Tables.<TableName>` with `Id`, `Model`, `Insert` types. Uses Rel8 for table definitions and simple queries, hasql-interpolate (`interp`/`[sql|...|]`) for complex joins:
```haskell
-- Rel8 table definition + simple queries
episodeSchema :: Rel8.TableSchema (Episode Rel8.Name)

-- hasql-interpolate for complex queries
getCurrentlyAiring :: Hasql.Statement () (Maybe Model)
getCurrentlyAiring = interp False [sql| SELECT ... FROM episodes e JOIN ... |]
```

Execute: `result <- execQuery (Table.getById id)`

## Role System

**Hierarchy**: User → Host → Staff → Admin (progressive permissions)

- **User**: View content, newsletter, account management
- **Host**: Upload episodes for assigned shows, create show blogs, submit events
- **Staff**: Station-wide blog posts, moderate content, manage multiple shows, manage store products and orders
- **Admin**: User management, system configuration, store settings

Enforcement: the role of a route is in its type, with `servant-auth-roles`. The route has the gate `RequireRole "cookie-auth" 'Host` (or `'User`, `'Staff`, `'Admin`) in place of a `Cookie` header:

```haskell
type Route =
  "dashboard" :> "stream-status"
    :> RequireRole "cookie-auth" 'Admin
    :> ReadFlash
    :> Servant.Header "HX-Request" HxRequest
    :> Servant.Get '[HTML] (Lucid.Html ())

handler :: Satisfies 'UserMetadata.Admin RoleAuth -> Maybe FlashMessage -> Maybe HxRequest -> AppM (Lucid.Html ())
handler (Satisfies _ auth) mFlash (foldHxReq -> hxRequest) = ...  -- auth.raUser, auth.raMetadata
```

- A gate admits its role and every role above it. A suspended user has the effective role `User`.
- The gate answers a failure before the handler runs: the login redirect for no session, and the "Access Denied" redirect for a role that is too low. A client that does not render HTML gets a plain 401 or 403.
- `App.Auth.Roles` holds the gate machinery. `RoleAuth` is abstract, so only the auth handler makes one.
- A show route for a Host puts `ShowGate 'Host` (`App.Auth.ShowGate`) in its path, in place of the slug capture and the role gate. The gate checks that the user may manage the show: Staff and Admin may manage every show, and a Host needs a `show_hosts` row. The handler receives the `Satisfies` and an `AuthorizedShow`. Only the gate makes an `AuthorizedShow`, so an `action` that takes one cannot run without the check.

  ```haskell
  type Route =
    "dashboard" :> "shows" :> ShowGate 'Host :> "episodes"
      :> ReadFlash
      :> Servant.Header "HX-Request" HxRequest
      :> Servant.Get '[HTML] (Lucid.Html ())

  handler :: Satisfies 'UserMetadata.Host RoleAuth -> AuthorizedShow -> Maybe FlashMessage -> Maybe HxRequest -> AppM (Lucid.Html ())
  ```

- `ShowGate` is `RequireRoleFor` (`App.Auth.ResourceGate`) with the show check. `RequireRoleFor` is a role gate that also checks one resource in the path, with a `ResourceHandler` from the Servant context. `showResourceHandler` in `App.Auth.Roles` is the show check. For a gate on another resource, add a `ResourceHandler` to the context in `API.hs`.
- A `ResourceHandler` returns `Granted`, `Refused` when the user may not have the resource, or `CheckFailed` when the check could not decide. After a `Refused`, the router tries the next route. A `CheckFailed` is the response.
- A check runs its own query, only on the routes that have the gate. Do not load a resource in the auth handler, because the auth handler runs on every gated route.
- The show check runs one query, `managedShowsStatement` (`App.Auth.ShowGate`). It loads the shows that the user may manage, in title order: the hosted shows for a Host, and every show for Staff and Admin. Each one is a `ManagedShow`, with a flag that is true when the user hosts the show. The check finds the slug in that list. The `AuthorizedShow` keeps the list (`getManagedShows`), so a show page runs no other query for the shows of the user. A rule about which of these shows a page lists is a pure function in the dashboard code, as `selectorShows` in `App.Dashboard.ShowContext` is.

## File Storage

**Backends**: Local filesystem (dev) or S3-compatible (prod/staging via DigitalOcean Spaces)

**Staged Uploads**: Two-phase commit pattern
1. Upload to staging with UUID token → `/api/uploads/audio`
2. Claim with `claimAndRelocateUpload` → moves to final location

**Structure**: `{audio,images,documents}/{resource-type}/{YYYY}/{MM}/{DD}/{slug}_{date}_{uuid}.{ext}`

Example: `audio/episodes/2024/09/27/show-slug_2024-09-27_abc123.mp3`

**Product Images**: Uploaded directly via `uploadProductImage` (no staged upload). Stored at `images/product-images/{YYYY}/{MM}/{DD}/{product-slug}_{uuid}.{ext}`. Uses Cropper.js for client-side cropping before upload.

## Development Commands

```bash
# Build & Run
just run              # Run server
just build            # Build all
just test             # Run tests
just test-liquidsoap  # Run Liquidsoap integration tests (~9 min)

# Formatting (ormolu 0.8.0.2 required)
just format-changed   # Format changed files
just hlint-changed    # Lint changed files

# Database
just dev-db-start / dev-db-stop / dev-psql
just dev-migrations-add NAME / dev-migrations-run / dev-migrations-reset
just dev-mock-data
```

See [README.md](README.md) for full setup, deployment, and release process.

## Server Logs

**ALWAYS use these `just` commands to view server logs. NEVER use raw `ssh` + `journalctl` directly.**

```bash
# Follow live (no args)
just prod-logs                  # All services interleaved
just prod-logs-web              # Web service only
just prod-logs-liquidsoap       # Liquidsoap only
just prod-logs-icecast          # Icecast only
just prod-logs-webhook          # Webhook only

# Query a time range (positional: since, until)
just prod-logs-web "2026-03-09 15:00" "2026-03-09 16:00"
just prod-logs-liquidsoap "2026-03-09 15:00"  # since only

# Staging: same pattern
just staging-logs / staging-logs-web / staging-logs-liquidsoap / etc.
```

**Note**: Production VPS timestamps are in the system timezone (check with `timedatectl`). Pass timestamps accordingly.

## Adding New Features

### New Route
1. Create directory `src/API/Feature/Action/Get/` with `Route.hs`, `Handler.hs`, `Templates.hs`
2. Add route type to `API/Types.hs`, server handler to `API.hs`, link to `API/Links.hs`
3. Add all three modules to cabal exposed-modules

### New Table
1. `just dev-migrations-add create_table_name`
2. Write SQL migration
3. Create `src/Effects/Database/Tables/TableName.hs`
4. Add to cabal exposed-modules

### Notifications
1. In `Effects.Notifications`, add a payload record that derives its JSON instances `via Payload`.
2. Add one constructor to `Notification`. The codec comes from the `Generic` instance. The kind text is the constructor name in snake case, such as `host_assigned`.
3. Add a generator for the constructor to `notificationGen` in `Test.Gen.Notifications`. Nothing checks this step.
4. Build. The compiler then asks for the new cases in `render` and `destination` in `App.Notifications`.
5. Call `notify` with an `Audience` at the place where the event happens.

A rename of a constructor changes its stored kind text. Do not rename a constructor that is in use. An event payload holds data. It holds no finished text and no URL, because `App.Notifications` builds both when the page renders. The staff message is the exception, because its text is its data. A new kind needs no migration. `notify` never fails its caller. It logs a database error and returns.

## Environment

- **Development**: Port 4000, PostgreSQL on port 5433, local file storage (`/tmp/kpbj`)
- **Staging**: DigitalOcean VPS, local PostgreSQL, DigitalOcean Spaces (`staging-kpbj-storage`)
- **Production**: DigitalOcean VPS, local PostgreSQL, DigitalOcean Spaces (`kpbj-storage`)

```haskell
data Environment = Development | Staging | Production
```

In Development, the app always uses local storage regardless of S3 env vars.

## Design Context

### Users

KPBJ serves three overlapping audiences:
- **Local community members** in the Sun Valley/Burbank area seeking connection to local radio, events, and neighborhood culture
- **Music enthusiasts** discovering independent and eclectic programming
- **Radio hosts and volunteers** managing shows, uploading episodes, and running station operations

Users typically arrive wanting to listen, discover shows, check the schedule, or (for hosts) manage content. The interface should serve all these needs without friction.

### Brand Personality

**Voice**: Direct, unpretentious, community-first
**Tone**: Authentic, welcoming, slightly irreverent
**Three words**: Honest, Local, Independent

The station embodies DIY community radio values—substance over polish, authenticity over slickness.

### Aesthetic Direction

**Visual tone**: Brutalist with purpose
- Monospace typography throughout (unified font stack)
- Bold 2px borders defining clear boundaries
- High contrast, minimal decoration
- Functional color only (status indicators, not decoration)

**References to draw from**:
- Web 1.0 simplicity and directness
- TUI (terminal user interface) aesthetics
- Newspaper layout clarity and information density
- Harsh Patel's design work

**What to avoid**:
- Decorative elements that don't serve function
- Corporate polish or startup aesthetics
- Excessive whitespace or "airy" layouts

**Theme support**: Light/dark modes via CSS custom properties. Multiple terminal-inspired color schemes available (default, solarized, gruvbox, dracula, nord).

### Design Principles

1. **Function dictates form** — Every element earns its place. If it doesn't help users listen, discover, or manage content, remove it.

2. **Honest materials** — Show the structure. Borders are visible, not hidden. Typography is monospace because that's what it is. No pretense.

3. **Information density over decoration** — Pack useful information tightly. Users scanning a schedule or show list should see maximum content with minimum scrolling.

4. **Consistent rhythm** — Use the spacing scale (4px base) and typography scale consistently. Predictable patterns help users navigate faster.

5. **Progressive disclosure** — Show what matters immediately. Details expand on interaction (HTMX fragments, Alpine toggles). Don't overwhelm the first view.
