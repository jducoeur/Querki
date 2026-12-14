# Implementation Plan (draft)

**Status: first draft, 2026-12-07. Open to revision.**

This turns docs 01–12 into an ordered, phased plan. Docs 01–12 hold the *why* and the detail;
this doc holds the *order*, what each phase must produce, and which decisions block which phase.
It refines doc 04's "candidate milestone ordering". The table at the end maps phases to those
milestones.

## How to read this

- Each **phase** ends in something **demoable** and **shippable without affecting the old client**.
- Each numbered **step** is meant to be roughly one PR-sized piece of work.
- **Exit criteria** are what "done" means for a phase, and always include the scenario tests for
  that phase passing at the current coverage floor.
- Decisions still open are marked **⟶ DECIDE** at the point where they block.

## Where we're starting from (state of master, 2026-12-07)

Things have moved since the June planning:
- **The 2.13 stepping-stone (doc 09, step 1) is already done.** Server, shared code and old client
  are on Scala **2.13.18**, sbt **1.10.11**, Scala.js **1.20.2**, Play 2.8.22, with **sbt-scoverage
  2.4.4** already in the build (server floor at 37% stmt / 40% branch).
- `querkiShared` is **53 files / ~6k lines**, with **135 `macroRW` sites**. It uses
  **scala-parser-combinators 1.1.2** (in `qtext`; there's no Scala 3 build of 1.x) and fastparse
  (only in the vendored `shocon` HOCON parser). Shared sources don't use **autowire**, which is only
  in the client and server. Good: the Scala 3 blocker stays out of shared code.
- autowire's wire format (as read by `ClientController.unpickleRequest`) is a form POST with two
  fields: `pickledRequest`, the upickle JSON of `autowire.Core.Request[String]`
  (`path: Seq[String]`, `args: Map[String, String]`), and `pickledMetadata`, the upickle JSON of
  `RequestMetadata`. That's simple to reproduce (doc 09, option b).

## Rules that apply to every phase

1. **Isolation (README, doc 04).** No behavior change to the old client. Server changes are
   additive (new routes, new shared helpers). Any old-client touch is surgical and called out in
   the PR.
2. **Scenario tests + coverage ratchet (doc 10).** Every phase adds to the client scenario suite;
   the scoverage floor only goes up, ending at 100. Use `$COVERAGE-OFF$` only with a written reason.
3. **Seams from day one (doc 10 / doc 12):** transport, clock, scheduler, id source, readiness as
   `IO`/`Signal`, async page registry, lazy-feature accessors.
4. **Bundle report watched every phase (doc 12).** Core packages never import from feature packages.
5. **Bootstrap 3 only through a thin helper layer** (doc 04, milestone 9), so the later move to
   BS5/Bulma is mostly a one-module change.
6. **Scala 3 style per doc 11.** Braceless only for short clauses.
7. **Fresh `data-test-*` hooks** for test selectors, rather than inheriting the old Selenium DOM
   contracts (doc 10, decision 4, confirmed). Flag any hook that has to go outside the new
   client's own code (server-generated HTML, shared code, Twirl), since that has broader impact.
8. **Imported JS libraries are evaluated one at a time, when we reach them** (decided
   2026-12-12). If keeping one (Raty, MarcoPolo, ...) is easy, keeping it is fine. But building our
   own Calico components is welcome, *provided* they reach reasonable parity-or-better with what
   exists now. This deliberately shifts from the July 2026 stance: reinventing the wheel is more
   acceptable now, especially where the result could be a useful toy for the Calico community.
9. **Anything library-like lives under `org.querki.*`** (decided 2026-12-12). This marks it as a
   candidate for open-sourcing under a freer license than Querki itself, like the existing
   `org.querki` jquery-facade and querki-jsext. Querki app code stays under `querki.*`. In practice:
   - Use a distinct sub-namespace (e.g. `org.querki.calico.*`) so it isn't confused with the old
     client's `org.querki.gadgets` / `squery` / `facades`, which get deleted in 9.4.
   - Library code must not import from `querki.*`. Consider a separate small sbt project for it
     once there's more than a component or two: the build then enforces the boundary, and later
     extraction is cheap.

---

## Phase 0: Shared code ready for Scala 3 (inside the existing build)

Groundwork that ships with the *current* product. None of it changes runtime behavior.

**Status (2026-12-12): implemented on the `client2` branch.** How it actually went, per step, is
noted in *Outcome* lines below. In summary:
- the shared code compiles under Scala 3 for Scala.js, in a new `querkiShared3Js` project
  (`scala/js3`);
- the 2.13 shared code compiles cleanly under `-Xsource:3`;
- golden tests in `scala/golden` run on both builds as part of `utst`, and agree.

0.1 **Upgrade scala-parser-combinators 1.1.2 → 2.x** in shared (JVM + JS). Fix the (usually
    small) API fallout in `qtext/LineTokenizer` and `LineParsers`. Check with `utst` + `ftst` and
    a local smoke run. Server-visible, so it ships as its own release.
    *Outcome: not possible on the server side.* Play 2.8.22, anorm 2.7.0 and ssl-config 0.4.3
    all depend on 1.1.2, and 2.x isn't binary-compatible, so sbt refuses the eviction. Instead:
    - the server and old client **stay on 1.1.2** (with a `build.sbt` TODO to bump with the next
      Play upgrade);
    - `querkiShared3Js` uses **2.4.0**;
    - the shared parser sources compile unchanged against both;
    - a **QText rendering golden test** (`scala/golden/.../QTextRenderingTests`) checks that the
      two versions render identically. They do, for the current samples.

    This means no server release is needed for phase 0. If a QText rendering difference ever
    shows up between server and new client, look at this version split first.
0.2 **Turn on `-Xsource:3`** for shared code and fix what it flags (wildcard types, auto-tupling,
    etc.). Mechanical; `-Xfatal-warnings` keeps us honest.
    *Outcome:* it's on for `querkiShared` (JVM + JS). The fixes:
    - postfix parser operators (`p *`, `p +`) rewritten as `p.*` / `p.+`, and the `postfixOps`
      imports dropped;
    - explicit types on three overrides whose inferred type changes in Scala 3 (`Wikitext.contents`
      is now declared `Seq[Wikitext]`; `CompositeWikitext.internal` is `String`);
    - `@nowarn` on two private-constructor case classes, whose `apply`/`copy` become private in
      Scala 3 (unused, so harmless).
0.3 **Add a Scala 3, JS-only build of the shared code.** We can't simply `crossScalaVersions` the
    existing project: one build needs shared at 2.13 (server + old client) *and* at 3 (new client)
    at the same time. **Decided 2026-12-12:** a plain second project definition over the **same
    source directories**, `querkiShared3Js` (name TBD), not sbt-projectmatrix. It stays inside
    the current build style, and its settings and dependencies are only what the Scala 3 client
    needs, carrying none of the existing project's baggage. Leave autowire out of its deps.
    **Exclude `scala/js/.../qtext/MainDecorator.scala`**: it turns relative links into `#!`
    hashes for the old client. The new client supplies its own (doc 14).
    *Outcome:* `querkiShared3Js` lives at `scala/js3` and is built with Scala 3.3.7 (the LTS line)
    and Scala.js. It reads `scala/shared` and `scala/js` (minus that `MainDecorator`) plus its own
    `scala/js3`, which holds a neutral `MainDecorator`. Its deps are upickle, scalatags, fastparse
    and parser-combinators 2.4.0. It isn't aggregated into the server, so it only builds when asked
    for (or via `utst`).
0.4 **Get all 135 `macroRW` sites compiling under upickle for Scala 3.** Fix the sealed-trait /
    `.type` singleton cases flagged in docs 05/06. Decide whether the vendored `shocon` needs to be
    in the Scala 3 build at all; if the client doesn't use it, exclude it there.
    *Outcome:* much smaller than feared. Scala 3's upickle derived every `macroRW` site except
    the two **value classes**, `TID` and `TOID`. Those now have hand-written picklers in shared code,
    producing the same `{"underlying":...}` JSON. Other Scala 3-only fixes:
    - `InlineParsers.inline` renamed to `inlineText`, since `inline` is a soft keyword in Scala 3;
    - `-language:implicitConversions` added to the new project.

    `shocon` stays: it compiles, and the only user is localization (old client today; the new one
    in phase 3.5).
0.5 **Wire-compatibility golden tests.** A small fixture set of pickled JSON for representative
    request/response types (incl. `RequestMetadata`, `ResponseWrapper`, `ApiException` subtypes,
    `ThingInfo`, `Wikitext`, and an autowire `Request`). The tests assert the 2.13 build and the
    Scala 3 build produce/accept identical JSON. **This is the safety net for the whole RPC layer.**
    *Outcome:* `scala/golden/src/test/scala` (munit), compiled into both `querkiShared` (2.13 JVM)
    and `querkiShared3Js` (Scala 3, run on Node). It has two suites:
    - `WireFormatTests`: 24 cases covering the types above. The expected JSON was captured from
      the 2.13 build *before* any pickler changes.
    - `QTextRenderingTests`: 13 cases (see 0.1).

    Both run in `utst`, which now runs `querkiShared/test` and `querkiShared3Js/test` before the
    server tests. **The autowire `Request` case is deferred to phase 2.3**, since the Scala 3 side
    has no counterpart until the new RPC client defines one. Its JSON shape is
    `{"path":[...],"args":{...}}`, per `ClientController`.

**Exit:** the old build behaves identically; the Scala 3 shared JS project compiles; golden
tests pass on both sides. *(Met 2026-12-12, pending the `utst`/`ftst` confirmation recorded in
the README log. parser-combinators 2.x for the server waits on the Play upgrade; see 0.1.)*

---

## Phase 1: Skeleton and proof of concept (doc 04, milestone 0)

Goal: a trivial Calico app, served by the real server, deployable to Test, **with the
module-splitting machinery proven end to end**.

**Status (2026-12-13): done on `client2` and checked in local Docker, except coverage (1.5,
open). The Test deploy (1.7) was skipped by choice.** Per-step *Outcome* notes below.

1.1 **New sbt project** `querkiClient2` (name TBD): Scala 3, Calico + Cats Effect + fs2,
    `ModuleKind.ESModule`, `fullLinkJS`. Depends on the Scala 3 shared project. scalafmt config for
    Scala 3 (doc 11). Not aggregated into the server's `test`, so old test runs are unaffected.
    *Outcome:*
    - Project `querkiClient2` in `client2/`, on Calico 0.2.3 (Cats Effect 3.5.7, fs2 3.11).
    - The new client's code is under package **`querki.ui`**, because `querki.client` is taken by the
      old client.
    - It isn't aggregated into the server at all: the server links it through `scalaJSProjects`, and
      `utst` / `fmt` / `fmtCheck` name it explicitly.
    - `client2/.scalafmt.conf` is on scalafmt 3.11.5 with the Scala 3 dialect, carrying over the
      house style. It doesn't set `project.git`: with that on, scalafmt silently skips files git
      doesn't track yet, so new files never got formatted. The root config still has it.
1.2 **Serve it.** Add it to the server's `scalaJSProjects` (sbt-web-scalajs) and serve the linker
    output from a **version-specific path** (`…/client2/<appV>/…`). Check how the `digest`/`gzip`
    pipeline handles a multi-file output directory (doc 12, item 4).
    *Outcome:*
    - The linked files are served at `/assets/client2/<appV>/…`. `client2Mappings` in `build.sbt`
      rewrites sbt-web-scalajs's file mappings to put them there; the linker keeps its default output
      directory.
    - Don't try this by renaming the linker's output directory to include the version. The linker's
      up-to-date check doesn't notice the new directory, so after a version bump it skips the link
      and sbt-web-scalajs fails listing a directory that was never written. This was found in the
      first local Docker build after a bump.
    - `digest` adds hash-prefixed copies but keeps the plain names. The entry page loads `main.js`
      through `Assets.versioned`, and its relative `import`s of `./internal-….js` resolve to the
      plain names in the same directory. Checked in the staged assets jar.
    - A non-release build that reuses an `appV` would share a directory; that's fine for snapshots.
1.3 **Parallel entry point (additive server change).** **Decided 2026-12-12 (doc 14):** the new
    client lives at **`/u2/:user/:space/...`**, an alternative to `/u/`, with **path-based
    routing** instead of `#!` hashes. It moves into `/u/` when the old client is removed.
    Add catch-all GET routes (`/u2/:user/:space/*rest`, plus `/c2/*rest` for space-less pages,
    tentatively decided, doc 14) that serve a new, small Twirl entry page. That page
    loads the legacy globals (jQuery, BS3 CSS/JS) as plain script tags, loads the new client with
    `<script type="module">`, and sets `<base href>` for relative content links. The old routes are
    untouched. API calls keep going to the existing `/u/.../_apiRequest` endpoints.
    **Access:** open while there's nothing real behind it. It gets gated in phase 3.7.
    *Outcome:*
    - `controllers.Client2Controller` and `views/client2.scala.html`. The routes are `/u2/:user/:space/`,
      `/u2/:user/:space` (redirects to the slash form), `/u2/:user/:space/*rest`, `/c2/` and `/c2/*rest`.
    - The entry page sets `<base href>` by reverse routing, so names come back URL-encoded.
    - It mounts the app into `<div id="app">`.
    - For the legacy globals it borrows the old client's `querkiclient-jsdeps` bundle, for now. That
      bundle goes away with the old client; rule 8 covers what replaces it.
    - There's no server-side test of the new routes yet; they're checked by hand in the local run.
1.4 **Prove lazy loading.** A stub "admin" page behind `js.dynamicImport`. Confirms Scala 3
    support (doc 12) and the versioned-path serving. Also simulate a missing chunk to check the
    failure is catchable.
    *Outcome:* `js.dynamicImport` works under Scala 3.3.7. The pattern:
    - core sees a page only as the `querki.ui.Page` trait;
    - `querki.ui.Features` holds the lazy accessors, the only place core names a feature;
    - the `ChunkLoader` seam turns a failed import into `ChunkLoadFailed`.

    The admin stub lands in its own chunk. Failure is covered by a test that fails loading on
    demand, and one that feeds the real loader a rejected import. For now a failure shows a
    "reload" message; phase 2.4 routes it through the shared 412/full-reload handler.
1.5 **Test harness skeleton.** jsdom env + munit-cats-effect; one test that mounts the app and
    asserts on the DOM. Link tests as ES modules if the jsdom env allows, else CommonJS (doc 12).
    scoverage enabled on the new project.
    *Outcome:* four munit-cats-effect tests in `utst` that mount the app, click, and load the real
    chunk.
    - **jsdom:** Scala.js's `JSDOMNodeJSEnv` runs only classic scripts, so the tests use the plain
      Node env with ES modules. They install jsdom's `window`/`document` (and its
      `AbortController`, which fs2-dom needs) as globals themselves.
    - **npm:** jsdom comes from npm in `client2/package.json`, so `mise run client-npm` is needed
      once. It's on jsdom 31.x, which needs Node 22.22, 24.15 or 26+. Node is pinned to the
      26 LTS line in `mise.toml`, so the tests don't depend on whatever Node a machine happens to
      have.
    - **Clicks:** Calico attaches listeners on a background fiber, so a click right after mounting
      can be lost. The tests pause briefly before clicking; that's a stopgap for 2.6's readiness
      signals.
    - **Coverage: not working, ⟶ DECIDE.** Scala 3's coverage (what sbt-scoverage uses on Scala 3)
      doesn't work on Scala.js. The instrumented tests fail to link, because the coverage runtime
      needs JVM-only internals of `TrieMap`. Instrumentation also crashes the compiler on
      `js.dynamicImport`. Coverage is switched off for the Scala 3 JS projects, so a global
      `sbt coverage …` still works. Options are in the README log.
1.6 **Bundle report** task (main-chunk size + which top-level packages are in it).
    *Outcome:* `mise run bundle-report`, which runs `querkiClient2/bundleReport` (code in
    `project/BundleReport.scala`).
    - It reports "up front" as `main.js` plus everything it imports statically, since the linker
      moves shared code into `internal-…` files that `main.js` imports. It then lists the lazy chunks.
    - It **fails if a feature package (currently `querki.ui.admin`) is loaded up front**.
    - First numbers: 2.1 MB raw / **311 KB gzipped up front**, almost all of it cats-effect, fs2 and
      cats. The admin chunk is 3 KB. For comparison, the old client's Closure-minified `main.js` is
      1.6 MB / 386 KB gzipped.
    - Closure isn't used for ES modules. Scala.js's own minifier is on by default for `fullLinkJS`;
      it renames identifiers but keeps line breaks.
1.7 **Docker/deploy path.** Confirm `mise run image` / `start` include the new client and that it
    reaches the Test environment.
    *Outcome so far:* local Docker works, at `appV` 3.0.2.0-SNAPSHOT. In the built image, run with
    `mise run start`:
    - `/u2/:user/:space/` and `/c2/…` serve the new client, with the right `<base href>`.
    - Clicking the button loads the admin chunk from `/assets/client2/3.0.2.0-SNAPSHOT/`.
    - There are no console errors.

    **Test deploy skipped (owner's decision, 2026-12-13):** the skeleton doesn't show enough to be
    worth it. Test sees the new client in a later phase, once there's something real to look at.

**Exit:** the hello page is served from local Docker and from Test at the new prefix; the lazy
chunk loads; a jsdom test runs under sbt with coverage; the bundle report prints.

---

## Phase 2: Foundations: handshake, RPC, API client, scenario harness (doc 04, milestones 1–2)

2.1 **Bootstrap handshake.** The entry page emits the pickled `RequestInfo` in a
    `<script type="application/json">` block, plus whatever route URLs are needed. The client reads
    it and builds the **`AppContext`** (the Ecology replacement, doc 04) as a `Resource`.
2.2 **Transport seam.** An abstract `Transport` (POST form/body → `IO[Response]`) with a real
    `fetch` implementation and a recording/fake implementation for tests.
2.3 **Scala 3 RPC client matching autowire's format** (doc 09, option b). Start with
    **hand-written stubs** for the handful of calls phase 2–4 need. Move to an `inline`/macro
    generator once the pattern is stable. Covered by the phase 0.5 golden tests plus a live check
    against the real server. **Add the autowire `Request` golden case here** (deferred from 0.5):
    the client's request type must pickle to the same `{"path":[...],"args":{...}}` that the
    server's `macroRW` of `autowire.Core.Request[String]` reads.
2.4 **`ApiClient`**: `ResponseWrapper` unwrap → current-user `Signal`; error translation
    (**412 → full reload**, 504 / 5xx → status line, else typed `ApiException`); `RequestMetadata`;
    a placeholder for history-mode call gating. Includes the **raw-AJAX wrapper** for the
    non-autowire endpoints (doc 08, §12.2). The stale-client reload handler is shared with the
    failed-chunk case (doc 12).
2.5 **Clock / scheduler / id-source seams** in `AppContext`.
2.6 **Scenario harness** (doc 10): the `ClientScenario[A] = StateT[IO, UiState, A]` DSL and the
    engine backend.
    **Decided (doc 10, decisions 1–3):** the real engine (Option A, booted once in a sibling
    JVM) wherever reasonable. The fake transport is built anyway, for the cases where the real
    engine is unreasonable. Setup code is not shared with the JVM mid-tests; names and patterns
    mirror them when convenient, to ease an eventual joint refactor once the backend is on Scala 3.
    jsdom only; no headless browser yet.
    This step is the biggest engineering item before any real UI, so it may be worth splitting:
    the DSL on the fake transport first, then Option A orchestration. Option A is the target, so
    the fake-transport stage is a stepping stone, not where the suite lives.

**Exit:** a scenario that boots (or connects to) the engine, loads the app, makes real RPC calls
(e.g. `getStandardThings`, `listSpaces`) and asserts on the results, including the 412 and
`ApiException` paths.

---

## Phase 3: App shell (doc 04, milestone 3)

3.1 **Path router** (doc 14): `/u2/:user/:space/<pageName>?params` as a `Signal[IO, Route]`
    over the History API, behind a `Navigator` seam so jsdom tests can drive it. Includes the
    **async page registry** (`name → IO[PageFactory]`, doc 12) and the catch-all ThingPage
    fallback, plus:
    - **interception of same-origin link clicks** (including relative links in rendered content)
      into `pushState` navigations;
    - **absorbing old hash URLs**: on load, or on clicking a link containing `#!name?params`,
      rewrite to the path form with `replaceState`, with no user action;
    - the **reserved-names list** (server endpoints such as `_handleInvite` and `_export.xml` that
      no client page may use), checked by a test;
    - the new client's own `MainDecorator` (leaves relative links alone).
    Start with a short timebox on `calico.router` and frontroute's Calico line. Hand-roll it if
    neither is current, on Scala 3, and testable under jsdom (doc 14 recommends not committing to
    frontroute).
3.2 **Global client state as Signals** (doc 08, §12.5): user, skill level, notification count, and
    a history-mode placeholder.
3.3 **Chrome:** menu bar, footer, `StatusLine`, page flash area, page title, the
    "rendered/ready" signal.
3.4 **The BS3 helper layer** (rule 5) and the **modal/dialog component** (doc 08, §12.1). Almost
    every later feature needs the dialog, so it's built here.
3.5 **Localization** (message bundles; gate rendering on readiness).
3.6 **Admin as the first real lazy chunk**: move the phase 1 stub into the real registry path.
    Nothing in it yet beyond a placeholder page; its real content is phase 8.
3.7 **Admin-managed access to `/u2/`** (decided 2026-12-12). A per-account flag in the user data
    says whether the account may use the new UI. A new **admin Console command** sets or clears it.
    The `/u2/` and `/c2/` entry routes check it, and show an unflagged user a short "not
    available" page or send them to the `/u/` equivalent.
    - This is an additive server change, but it touches persisted user data, so review it as one.
    - **Decided 2026-12-12: the flag lives in the `UserSession` persisted user state, alongside
      Skill Level.** `UserSession` (`querki/session/UserSession.scala`) is a `PersistentActor`
      (`persistenceId = "user<oid>"`) whose `UserState` snapshot is the existing home for per-user
      preferences. Today Skill Level gets there via `UserFunctions.setComplexity` → the
      `SetSkillLevel` event. So:
      - add a new persisted event (e.g. `SetNewUiAccess(enabled)`) with a fresh Kryo
        registration;
      - add a new tagged field to `UserState` with a sensible default;
      - expose the flag through `FetchUserSessionInfo` / `UserSessionInfo` (or a sibling message)
        so the entry routes can check it.

      The admin Console command sends the event to the target user's `UserSession`. No MySQL
      schema change is needed.
    - **Kryo evolution:** the owner's understanding is that adding a new field is safe, while
      changing or deleting existing fields is dangerous. **Reality-check this before
      implementing**: confirm how our `@KryoTag` / tagged-field serializer setup (`KryoInit`)
      treats a snapshot that lacks the new tag, and what value the field gets. Add a test that
      deserializes an old-shape `UserState`. If it doesn't hold, fall back to a new snapshot
      class, leaving the old one readable.
    - In phase 9 this folds into the user's UI choice (old / new / none), made from the user
      menu. Design the 3.7 state with that in mind (see phase 9).

**Exit:** navigation between placeholder pages works in a scenario, including back/forward and an
old `#!` URL that lands on the right page with a path URL; the
dialog component is exercised; the bundle report shows admin outside the main chunk.

---

## Phase 4: Identity and read-only viewing (doc 04, milestones 4–5)

**This is the first dogfooding point:** someone can read real Spaces on Test through the new
client.

4.1 **Identity** (doc 08, §8): login/logout, signup, TOS check at boot, invitation landing,
    password reset, account page (read-only parts). The composable page-as-a-step flows
    (doc 08, §12.3) are plain `IO` composition here.
4.2 **QText display**: insert server Wikitext/HTML, **rewrite links** (doc 01 §4, QTextUtils),
    no interactive hooking yet ("approach (a)-lite", doc 04).
4.3 **ThingPage** (`getThingInfo` + `getThingPage`), **ViewPage**, the `prop` param, the
    unknown-Thing / model-loop errors.
4.4 **IndexPage / space list**, **InfoPage**.
4.5 **Search**, **notifications** (bell + page, polling as an fs2 `Stream` on the scheduler
    seam), **email unsubscribe**.
4.6 **Photo display path** (doc 07, §9 steps 1–2): thumbnail, target, view dialog, carousel.
4.7 **Conversations, read-only** (display existing comments), if it fits; otherwise it moves to
    phase 6.

**Exit:** scenarios cover login → space list → Thing pages → search → notifications → logout on
the real engine. Coverage floor raised meaningfully. Readers can use Test on the new prefix.

---

## Phase 5: Decision point: server HTML and edit controls (doc 04, milestone 6)

Short and prototype-driven; it gates phase 6.

**Decided 2026-12-12 (owner):**
- **Approach (a): hook the server-rendered edit controls.** Stay as close as possible to the
  current architecture, with an eye to gradually reworking it into something saner later
  (evaluating (b), client-rendered controls, per control over time). This phase is therefore
  mainly a proof of (a) under Calico plus the lazy edit chunk, not a bake-off.
- **Editing lives in its own lazy chunk** (doc 12, decision 3). Editable fields on ordinary pages
  are possible but unusual, and Anonymous is read-only, so most users never need the edit code.

5.1 **Prototype** hooking server-rendered edit controls (approach a) for two or three control
    types (text, select, checkbox), each with per-field auto-save and the flush-before-navigate
    guarantee (doc 05, §8.3).
5.2 **Lazy hook-up from a viewed page.** QText display (4.2) recognizes server-rendered edit
    controls in the content. For a signed-in user it shows them plain or disabled, loads the edit
    chunk, then hooks them. For Anonymous it never loads the chunk, and the controls stay inert.
    Scenario coverage for both, plus the stale-chunk failure path (doc 12).
5.3 *(Optional, small)* sketch approach (b) for one control, only to note what a later
    migration would look like. No decision depends on it.
5.4 **Lift `propPath` into shared code** (doc 04 isolation note, doc 05 §8.2): additive, and it
    de-risks the old client too.

**Exit:** approach (a) proven for the prototype controls, from both an edit page and a viewed
page; the edit chunk shows up separately in the bundle report; the prototype is kept as the start
of phase 6.

---

## Phase 6: Editing (doc 04, milestone 7)

Follow doc 05, §9's sub-ordering. Summary:

6.1 Input-control infra + auto-save + flush-on-navigate.
6.2 `EditInstancesPage` (+ paginator, CreateAnother), then `EditSpaceInfoPage`.
6.3 The reactive property forms (`CreateNewProperty`, `AddExistingProperty`). These are the
    Scala.Rx → Signal proof and need no server HTML.
6.4 **Model Designer** full assembly, including the **drag-and-drop reorder replacement**.
    ⟶ **DECIDE when we get there, not before.** The owner may ask for both a library-based and
    a hand-rolled implementation side by side, to compare their impact. He leans mildly toward
    hand-rolled *if* it yields a good Calico abstraction (which would go under `org.querki.*`,
    rule 9, and might be offered upstream). Real geometry may need the thin headless-browser tier
    (doc 10).
6.5 The remaining editors: rating (Raty), date (native input vs. a picker), tag set and tag input
    (MarcoPolo/manifest; this is core UX), auto-growing textareas, dependent inputs. Per rule 8,
    each imported library gets its own keep-or-replace call at that point (⟶ **DECIDE** per
    component). A replacement must reach parity-or-better, and anything reusable goes under
    `org.querki.*`. **Large Text and Function controls: straight parity only.**
    They'll be replaced by a real QL/QText code editor in a later project (phase 11), so don't
    invest in them beyond matching today's behavior. Keep them behind a clean component boundary
    so the replacement can swap in.
6.6 **Photo upload** (doc 07, §9 steps 3–5): File API + fetch/XHR, drop the dead
    load-image/canvas-to-blob, and optionally the `propId` server parameter cleanup.
6.7 **Conversations** (add/delete comments), if not done in phase 4.
6.8 **`_createAndEdit`**, delete flows (datamodel), skill-level chooser.

**Exit:** a member can create and edit Things and Models end to end in the new client, with
scenarios covering auto-save, validation errors and navigation-flush.

---

## Phase 7: Owner features (doc 04, milestone 8, part 1)

These go in the lazy "design"/"sharing" chunk(s) (doc 12); whether that's one chunk or two is
decided from bundle numbers here.

7.1 **Security / sharing** per doc 06, §11: permission grid → `Saveables`/`ItemList` →
    sharing tabs → members → invitations (needs the collaborator-autocomplete cleanup + the
    autocomplete component from 6.5) → custom roles + shareable invites.
7.2 **Publication** (reuses security `OnePerm` + editing save paths).
7.3 **History**: view-as-of mode (turn on the API-client gating from 2.4), revert, **undelete**.
7.4 **Advanced page**, **Explore** (QL sandbox), **create Space**, **import/export**.
7.5 **Apps** (extract/add), which needs the **jstree replacement** (⟶ **DECIDE**; shared with the
    generic tree display).

## Phase 8: Admin, console and the remainder (doc 04, milestone 8, part 2)

8.1 **Admin** (in its chunk since phase 3): users, pending users, levels, statistics, monitor,
    space timing (polling → `Stream`).
8.2 **Console**, **Print**, anything left in doc 02 not yet covered.
8.3 **Bundle review:** final chunk layout from measurements.
8.4 Coverage ratchet to **100%** (nuanced).

---

## Phase 9: Parity, cutover, and removing the old client

9.1 **Parity audit** against doc 02 (every feature and API call) and the old client's behavior.
    The thin headless-browser smoke tier (doc 10) for the geometry-sensitive bits, if still needed.
**How users choose (decided 2026-12-12):** a new item in the **user menu at the top right**, next
to the skill-level choice, switches between the old and new UIs. Users are never expected to edit
URL paths. Opt-in versus opt-out is only a question of which UI a user gets when they haven't
chosen:
- **Store the user's explicit choice, not the effective UI.** Keep it in `UserState`
  (phase 3.7) as an optional choice (none / old / new). The default for users with no choice
  comes from server config (e.g. `querki.newClient.default = old | new`). Flipping from opt-in to
  opt-out is then a config change, not a data migration, and users who explicitly chose the old
  UI keep it after the flip. Anonymous users always get the default.
- **Admin gating (3.7) folds into this.** Before the beta the menu item appears only for flagged
  accounts. In the beta it appears for every signed-in user, controlled by a config switch such as
  `querki.newClient.access = flagged | everyone`.
- **The menu item exists in both clients.** In the new client it's ordinary work. In the
  **old client** it's a deliberate, surgical behavior change (rule 1): one menu item, modeled on
  the existing skill-level item, that calls the same API and navigates. Call it out in the PR.
- **API:** a new `UserFunctions` call (e.g. `setUiChoice`) alongside `setComplexity`. That's a
  shared-trait change, so both sides get touched. It sends a new persisted event to
  `UserSession`. The Kryo reality-check from 3.7 applies, including what an `Option` field reads
  as from an old snapshot (possibly `null`, which must be mapped to "no choice").
- **Landing on the same page:** after switching, navigate to the equivalent URL. Old → new: the
  current `/u/...#!X` URL works through the redirect, since the router absorbs the hash. New → old:
  `/u/:user/:space/X` already works through the existing `thingRedirect`.

9.2 **Opt-in beta:** default `old`, menu item visible to everyone signed in. Users whose
    effective choice is new are redirected from `/u/...` to `/u2/...`. The browser carries any
    `#!` fragment across the redirect, and the new client's router absorbs it (doc 14). This is
    the first server change that touches the *existing* entry path, so it's flagged and reviewed
    accordingly.
9.3 **Opt-out, after burn-in:** switch the config default to `new`; the same menu item now takes
    people back to the old UI. Server-generated links (emails, notifications,
    `PublicUrlDefinitions`, the signup-validation link) switch from `#!` to path form. Keep this
    going for at least one release.
9.4 **Remove the old client** and **move the new one into `/u/`**:
    - Serve the new entry page from `/u/` and `/c/`, keeping the server endpoints ahead of the
      catch-all.
    - 301 `/u2/...` → `/u/...` so beta-era links keep working.
    - Retire `thingRedirect`'s redirect-to-hash and the `_escaped_fragment_` hack (doc 14).
    - Remove `querkiClient`, its `jsDependencies`, the vendored `org.querki.*` framework and
      facades, the coverage exclusions in `build.sbt`, the Scala 2.13 shared-JS variant if nothing
      else needs it, and the old functional tests that drive the old client.
    - Update CLAUDE.md.
9.5 *(Optional, later)* revisit **sloth** to unify RPC across server and client (doc 09, option a).

## Phase 10: Fast-follow: UI framework modernization

Replace Bootstrap 3 with a current Bootstrap or Bulma (doc 04, milestone 9). The helper layer
from rule 5 should make the client side mostly a one-module change; the server-rendered markup
and user content are the real work.

## Phase 11 (later, a separate project): QL/QText editor support

Recorded 2026-12-12 as a medium-term objective *after* this project; it doesn't change anything
here beyond the 6.5 note. Editing Large Text and Function values is currently miserable. QL and
QText are each fairly complex, they are intertwined, and complex expressions get edited with no
IDE support. The follow-up adds proper editor support, above all **syntax coloring that is
visually distinct for each language**, so you can see which one you're working in. The Large Text
and Function controls get replaced by something far fancier.

---

## Decisions, and the phase each one blocks

| Decision | Blocks | Recommendation |
|---|---|---|
| Shared Scala 3 project shape (second project vs. projectmatrix) | 0.3 | **Decided:** separate second project over the same sources |
| New-client route prefix | 1.3 | **Decided:** `/u2/` alongside `/u/`, path-based routing, moves to `/u/` at 9.4 (doc 14) |
| Home for space-less pages | 1.3 | **Tentatively decided:** `/c2/` mirroring `/c/` |
| Who can reach `/u2/` before the beta | 1.3 / 3.7 | **Decided:** open at first; from about phase 3, a per-account flag set by an admin Console command |
| Where the access flag is stored | 3.7 | **Decided:** `UserSession` persisted `UserState`, like Skill Level; new field (verify Kryo add-field safety first) |
| Router library | 3.1 | timebox `calico.router` (frontroute not a priority); else hand-roll |
| RPC approach | 2.3 | bespoke autowire-compatible (doc 09 b), hand-written stubs first |
| Scenario backend A vs. B | 2.6 | **Decided:** A wherever reasonable; fake transport built anyway |
| Share test vocabulary with JVM mid-tests | 2.6 | **Decided:** no shared code; names and patterns parallel when convenient |
| Headless-browser tier | 9.1 | **Decided:** deferred; jsdom first |
| Test selectors | all | **Decided:** fresh `data-test-*`; flag hooks outside the new client |
| Server-HTML strategy | 5 | **Decided:** approach (a), hook server-rendered controls; rework gradually later |
| Edit chunk placement | 5 | **Decided:** its own lazy chunk; never loaded for Anonymous |
| Drag-drop reorder | 6.4 | **Deferred** to then; possibly both implementations side by side; mild lean to hand-rolled if it makes a good Calico abstraction |
| Tag autocomplete, date, rating (and other imported libs) | 6.5 onward | per component at the time (rule 8): keep if easy, else our own Calico component at parity-or-better |
| Namespace for library-like code | all | **Decided:** `org.querki.*` (rule 9) |
| Tree (jstree) replacement | 7.5 | at the time |
| Owner chunk layout | 7 / 8.3 | from bundle measurements |
| Opt-in mechanism for beta | 9.2 | **Decided:** user-menu item (next to skill level) in both UIs; stores explicit choice; default from config, flipped for opt-out |
| Crawler handling on path URLs | 9.4 | post-cutover nicety (doc 14) |

## Main risks

- **Pickle wire compatibility** between the 2.13 server and the Scala 3 client. Mitigated by the
  phase 0.5 golden tests, which must stay in CI for the life of the project.
- **Shared code under Scala 3** (135 `macroRW` sites, parser-combinators): bounded but tedious;
  phase 0 surfaces it before any UI work depends on it.
- **sbt-web-scalajs + ES modules + digest:** unverified combination; phase 1 exists partly to
  flush this out.
- **Option A orchestration** (engine JVM + Node tests under one sbt run): the biggest
  infrastructure item; can be staged behind the fake transport.
- **URL change** (doc 14): old links in the wild depend on forwarding (the beta redirect plus
  in-client hash absorption), so the absorption code needs good scenario coverage and stays in
  the client indefinitely.
- **Scope creep from "while we're here" redesigns.** The rewrite reproduces existing behavior;
  UI and UX changes (including Bootstrap) come after cutover unless a replaced JS library forces
  a change.

## Mapping to doc 04's candidate milestones

| Doc 04 milestone | Phase(s) here |
|---|---|
| 0. Scaffolding | 0 (shared prep, new), 1 |
| 1. Bootstrap + env | 2.1, 2.5 |
| 2. API client | 2.2–2.4 |
| 3. Router + chrome | 3 |
| 4–5. Read-only viewing, simple pages | 4 |
| 6. Server-HTML decision | 5 |
| 7. Editing | 6 |
| 8. The rest | 7, 8 |
| *(new)* Cutover | 9 |
| 9. BS3 modernization | 10 |
