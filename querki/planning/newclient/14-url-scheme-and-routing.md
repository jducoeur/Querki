# 14 — URL scheme and routing

Decided by the owner 2026-12-12 (doc 13, phase 1.3). This doc records the decision, what it
implies, and where each piece lands in the implementation plan.

## The decision

- The new client lives under its **own path prefix**, **`/u2/`**, as an *alternative* to `/u/`:
  `/u2/:user/:space/...`. When the old client is removed, the new client moves into `/u/`, and
  `/u2/` URLs forward there.
- It uses **path-based routing** (History API), not the old `#!` hash scheme:
  `/u2/jducoeur/cookbook/Chocolate-Cake` rather than `/u/jducoeur/cookbook/#!Chocolate-Cake`.
- Old hash URLs are **absorbed automatically**: the new client rewrites them to the path form
  with `history.replaceState`, so no user action is needed.
- We accept that this breaks strict URL compatibility. Old URLs stored elsewhere on the web are
  handled by **forwarding**, not by keeping the old shape.

## What the current scheme looks like (as of 2026-12-12)

- **Page URLs:** `/u/:user/:space/#!pageName?params`. The old client's `PageManager` parses the
  hash. Its `QuerkiUIUtils.thingUrl` builds `#!<thingId>`. `ThingPage` hard-codes
  `#!recent-space-changes`.
- **Space-less pages** go through `/c/#!...`, for example the signup validation link
  `c/#!_validateSignup?...` built in `PersonModule`. `/` and `/help/` are also client pages.
- **Path-style URLs already exist on the server.** `GET /u/:user/:space/*thingId` →
  `ClientController.thingRedirect` redirects to `/u/:user/:space/#!thingId`. `LinksEcot.thingUrl`
  already produces path-style URLs (`/u/owner/space/<thingId>`). So the server has half-adopted
  path URLs, and the redirect turns them back into hashes.
- **Links inside user content are relative.** QL/Wikitext renders a Thing link as
  `[Display](Thing-Id)`. On the JS side, `scala/js/.../qtext/MainDecorator.adjustUrl` "hashifies"
  every relative link into `#!Thing-Id`. On the JVM side `MainDecorator` is empty, so `/raw`
  pages get the plain relative links.
- **Server-generated hash URLs** (these are the forwarding cases):
  - `ClientController.thingRedirect`
  - `PublicUrlDefinitions` (`#!_createAndEdit?model=...`)
  - `PersonModule` (`c/#!_validateSignup?...`)
  - `InvitationNotifierEcot` (`help/#!What-is-Querki`)
  - `IdentityCommands` (a hard-coded link)
  - Anything else that ends up in emails or notifications.
- **The `_escaped_fragment_` crawler hack** in `ClientController.space` sends crawlers to `/raw`.
  With path URLs the server can see the whole page path, so crawlers can be handled more directly.
- **Server endpoints share the space's path namespace:** `_apiRequest`, `_handleInvite`,
  `_handleInvite2`, `_joinLogin`, `_joinSpace`, `_getCollaborators`, `_photoUpload`,
  `_export.xml`, `_marcoPolo`. Client page names also often start with `_`, such as
  `_createAndEdit` and `_validateSignup`.

## The new scheme

| Old | New |
|---|---|
| `/u/:user/:space/` (Space root) | `/u2/:user/:space/` |
| `/u/:user/:space/#!Thing-Id` | `/u2/:user/:space/Thing-Id` |
| `/u/:user/:space/#!_page?a=b` | `/u2/:user/:space/_page?a=b` (a real query string) |
| `/c/#!_page?a=b` (space-less) | `/c2/_page?a=b` ⟶ **DECIDE** (see below) |
| `/`, `/help/...` | unchanged until cutover; `/help/X` can redirect to the new client once it's the default |

Notes:
- **One flat level under the Space.** Querki's page model is "a page name plus parameters", so
  routes stay flat: `/:user/:space/<pageName>`. Don't introduce nested page paths without a
  reason. Flat paths keep relative links in user content working (next point) and keep the
  router trivial.
- **Relative links in content just work** if the entry page sets
  `<base href="/u2/:user/:space/">`. `[Display](Thing-Id)` then resolves to
  `/u2/:user/:space/Thing-Id`. The new client intercepts same-origin link clicks and turns them
  into `pushState` navigations instead of page loads. *(Check that `<base>` doesn't disturb
  anything else the page loads by relative URL. The alternative is resolving links in the
  client's own decorator.)*
- **`MainDecorator` is shared code with old-client behavior baked in.** `scala/js/` is the JS
  source root of `querkiShared`, so `querkiShared3Js` (phase 0.3) would pick up the hashifying
  `adjustUrl`. The new project must **exclude that file and supply its own** `MainDecorator`, one
  that leaves relative links alone (and absorbs content links that literally contain `#!`). This
  is the first concrete case of doc 10 decision 4's "flag anything outside the new client's own
  code". It stays inside the new project, but only because 0.3 gives that project its own source
  list.
- **Reserved names.** API and server endpoints keep living under `/u/:user/:space/_...`, and the
  new client calls them there; they're API, not pages. The `/u2/` GET catch-all serves the entry
  page for every path. At cutover, when the new client moves into `/u/`, the specific server
  routes must stay ahead of the catch-all in `routes`, and **no client page may take a name the
  server already uses** (`_handleInvite`, `_joinSpace`, `_getCollaborators`, `_export.xml`,
  `_marcoPolo`, ...). Keep a list in the router code and test it.
- **Thing IDs in paths** already appear as path segments today (`thingRedirect`, `LinksEcot`), so
  the `toThingId` / `SafeUrl` encodings are known to be path-safe.

## Absorbing old hash URLs

The fragment never reaches the server, so the rewrite has to happen in the browser. It works in
three places, and only the first needs the new client to exist:

1. **Inside the new client** (permanent): at startup, if the location has a `#!` fragment, parse
   it with the old grammar (`name?params`) and `replaceState` to the path form. Same for clicks on
   in-content links that literally contain `#!...` (old content written by hand, or pasted
   `querki.net/u/.../#!...` URLs). This is the piece the owner asked for. It belongs in the
   **router (phase 3)**.
2. **Opt-in beta (phase 9):** when an opted-in user requests `/u/:user/:space/...`, the server
   redirects to `/u2/...`. **Browsers carry the fragment across a redirect** whose `Location` has
   none, so `/u/x/y/#!Foo` → `/u2/x/y/#!Foo` → (step 1) `/u2/x/y/Foo`. Old bookmarks and emailed
   links reach the new client with no special server work beyond the redirect.
3. **After cutover:** the new client is at `/u/`, so old hash URLs land on it directly and step
   1 handles them. `/u2/...` URLs from the beta get a plain server-side 301 to `/u/...` (paths
   only, so no fragment problem). `thingRedirect`'s redirect-to-hash is replaced by serving the
   entry page.

Server-generated links (the list above) keep emitting the old form until the default flip;
forwarding covers them. At the flip they switch to path form. This is a small server change, so
it's flagged in phase 9.

## Router: frontroute vs. alternatives

The owner asked whether to adopt **frontroute** (frontroute.dev, docs for a `0.17.x-calico`
line). Findings as of 2026-12-12:
- The project is primarily a **Laminar** router with an Akka-HTTP-style directive API, and it is
  maintained: latest tag `v0.20.0-M5`, March 2026. Its published artifacts are Scala 2.13
  (`_sjs1_2.13`). The organization moved from `io.frontroute` to `dev.frontroute` at 0.19.1.
- The **Calico flavor could not be verified.** Its docs page is versioned `0.17.x-calico`, which
  matches the 0.17 line from 2023. I found no Calico artifact coordinates, no evidence of Scala 3
  builds, and no sign of Calico work since. Treat it as possibly abandoned until shown otherwise.
- **Calico has its own small router module** (`calico.router`, built on `fs2.dom.History`).
  Verify its current state at phase 3.
- **Querki's routing needs are small:** one flat page-name segment plus query params under
  `/:user/:space/`, a handful of space-less pages, link interception, the hash-absorbing rewrite,
  and the async page registry from doc 12. A hand-rolled router is a few hundred lines: a
  `Signal[IO, Route]` fed by `popstate`, with `pushState`/`replaceState` behind a small
  `Navigator` seam, so jsdom tests can drive it.

*(Owner, 2026-12-12: frontroute was only a bookmark to discuss, with no attachment to it.)*

**Recommendation:** don't commit to frontroute. At phase 3, spend a short timebox checking
`calico.router`, and frontroute's Calico line if it turns out to be alive and on Scala 3. If
neither fits cleanly (Scala 3, current Calico, testable under jsdom), hand-roll it. The routing
surface is small enough that a dependency is not a clear win, and an unmaintained one would be a
liability for exactly the years-long life this client is meant to have.

## Open decisions

1. **Space-less pages:** `/c2/` mirroring `/c/`. *Tentatively accepted by the owner
   2026-12-12.*
2. **Whether `<base href>` or the client's own decorator resolves relative content links.**
   Decide in phase 3 from a prototype; both are cheap.
3. **Crawlers:** once page paths reach the server, whether to serve server-rendered HTML for bots
   directly on the path URL instead of the `_escaped_fragment_` → `/raw` redirect. This is a
   post-cutover nicety, not a blocker.

## Where each piece lands in doc 13

- **0.3:** `querkiShared3Js` excludes `scala/js/.../MainDecorator.scala`; the new client supplies
  its own.
- **1.3:** the `/u2/:user/:space/*rest` (and `/c2/*rest`) catch-all routes serve the new entry
  page; the entry page sets `<base>`.
- **3.7:** admin-managed access. A per-account flag, set by an admin Console command, gates
  `/u2/` and `/c2/`. Until then the routes are open.
- **3.1:** the path router, link interception, hash absorption, the reserved-names list, and the
  router library timebox.
- **9.2:** the opt-in redirect from `/u/` to `/u2/` (fragment carried by the browser). Users
  choose through a user-menu item in both UIs, never by editing URLs.
- **9.3:** opt-out. Server-generated links switch to path form.
- **9.4:** move the new client into `/u/`, 301 `/u2/` → `/u/`, and retire `thingRedirect`'s
  hash redirect and the `_escaped_fragment_` hack.
