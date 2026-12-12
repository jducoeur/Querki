# Mapping to Calico — First-Pass Thinking

This is the bridge between the inventory (docs 01–03) and the eventual step-by-step implementation
plan. It is **exploratory**, not decided. It records how current concepts plausibly map onto
Calico / Cats Effect / fs2, the hard problems, and a candidate ordering.

Calico primer (for reference): a Calico component is a `Resource[IO, dom.Node]`. The DSL
(`calico.html`) builds nodes; reactive content comes from fs2 `Signal[IO, A]` rendered via methods
like `.renderable` / signal-valued children/attrs. State is `SignallingRef[IO, A]`. Lifecycle and
cleanup are tied to the `Resource` scope — so "unmount" automatically releases subscriptions,
listeners, timers. This is the structural win over Scala.Rx (no `Ctx.Owner` leak).

---

## Concept mapping

| Current | Calico / CE replacement | Notes |
|---|---|---|
| `Gadget` / `ManagedFrag` (single-use Scalatags wrapper w/ `elemOptRx`) | `Resource[IO, dom.Node]` (a Calico component) | The whole lifecycle concept is native to Calico. |
| `GadgetRef` + `<= / <~` (reactive holes) | signal-valued children: `someSignal.map(renderChild)` mounted as a child | This is *the* idiom shift. Most `GadgetRef` usage becomes "a child whose content is derived from a Signal." |
| `Var[T]` / `Rx{}` (Scala.Rx) | `SignallingRef[IO, T]` / `Signal` (fs2) | Direct conceptual map. `.now` → `.get` (in IO); `()=` → `.set`. |
| `Ctx.Owner` ownership (leaky) | `Resource` scope | Cleanup is automatic; the leak disappears. |
| `Ecology` / `ClientEcot` / `interface[X]` (service locator) | An explicit environment record threaded as a value, built once in a `Resource` (or `Reader`-ish) | Don't reproduce the registry; pass a small `AppContext` (DataAccess, Router, StatusLine, ApiClient, etc.). Some may be `IO`-returning services. |
| `PageManager` hash router | A path router: `Signal[IO, Route]` over the History API (`popstate`); the app renders `route.map(renderPage)` | **Superseded 2026-12-12 (doc 14):** path-based URLs under `/u2/`, with old `#!name?params` URLs absorbed and rewritten automatically. Likely hand-rolled (small). |
| `Page.pageContent: Future[PageContents]` | `def page(...): Resource[IO, dom.Node]` that does its loads in `IO` | `Future` → `IO`. Async loads become `IO` in the component's setup. |
| `Client[XFunctions].foo().call(): Future` | thin `IO` wrapper over autowire `.call()` | `IO.fromFuture`. Keep autowire/upickle. |
| `StatusLine` (mutable toast) | a `SignallingRef[IO, Option[StatusMsg]]` rendered globally | Straightforward. |
| `DataAccess` mutable globals (`mainThing`, etc.) | explicit state in the env / passed down | Good chance to fix the "horrible side-effecty `setThing`" the code complains about. |
| Server-HTML hooking (`Gadgets.createGadgets`, `HookedGadget`) | **The hard problem — see below.** | No clean native answer; needs a design. |
| Scalatags construction | Calico `html` DSL | Mechanical but voluminous translation across all pages/gadgets. |
| jQuery DOM ops | scalajs-dom directly | Retire jQuery feature-by-feature. |

---

## The hard problems (call these out early)

### 1. Server-rendered HTML + class-based hooking
Querki's server emits large HTML chunks (rendered QL/Wikitext, and — critically — **edit forms**)
that the client must "bring to life" by matching CSS classes to behavior (`Gadgets.createGadgets`
→ InputGadgets that auto-save). Calico fundamentally wants to *own* its DOM via `Resource`-managed
nodes; here a big subtree arrives as an opaque `innerHTML` string.

Options to evaluate:
- **(a) Keep the hook model.** After inserting server HTML, scan for known classes and mount Calico
  components *onto/around* those existing elements. Calico can manage a node it didn't create, but
  this fights the grain and the lifecycle story gets murky (who owns the node?).
- **(b) Move rendering to the client.** Have the server return *structured data* (it largely can —
  e.g. `getOnePropertyEditor` returns editor descriptors) and render editors client-side as real
  Calico components. Cleaner long-term, but a bigger server-coupling change and more work.
- **(c) Hybrid.** Keep server HTML for read-only display content (QText/Wikitext — low interaction,
  just needs link-rewriting), but render *interactive* content (edit forms) client-side from data.
  This is probably the sweet spot, and matches where the value is.

**This decision gates the editing rewrite** and should be made before the editing milestone (it's
the biggest single feature). Display-only QText can ship much earlier with approach (a)-lite (insert
HTML, rewrite links, no real hooking needed).

### 2. The bootstrap handshake
Currently the Twirl page injects `clientRoutes` + pickled `RequestInfo` and calls
`QuerkiClient.start()` / `pageManager.setRoot()`. The new client (a Calico `IOWebApp`) needs an
equivalent: read the pickled `RequestInfo` (from a global var or a `<script type=application/json>`
the server emits), get the routes table (or replace `clientRoutes` with a typed/known route set),
and mount into the root element. Decide whether to keep the exact Twirl contract (lower risk,
parallel-deployable) or define a new entry page for the new client.

### 3. Tag autocomplete, file upload, trees, dates
The unmaintained-JS replacements (doc 03). Each is a mini-project. Tag autocomplete (MarcoPolo) and
photo upload (jQuery-FileUpload) are the two that carry real UX weight and no trivial swap.

### 4. autowire over IO + the `ResponseWrapper`/error envelope
The current `ClientImpl` does important cross-cutting work on *every* call: unwrap
`ResponseWrapper` (sync current user), and `translateServerException` (412→hard reload, 504/5xx→
status, else typed `ApiException`). The new `IO`-based API client must preserve all of this — build
it as a single wrapper service early, since every feature depends on it.

---

## Candidate milestone ordering (rough, to refine into the real plan)

> **Superseded for ordering purposes by [doc 13](13-implementation-plan.md)** (2026-12-07), which
> refines these milestones into phases and maps back to the numbers below. Kept here for the
> reasoning.

The guiding principle: stand up the skeleton + the cross-cutting services first, then ship
read-only viewing, then the interactive features in increasing order of difficulty.

0. **Project scaffolding.** New sbt sub-project (`querkiClient2`?) depending on `querkiSharedJs`,
   pulling in Calico/CE/fs2. Gets a trivial Calico app rendering "hello" into a root element,
   deployable in parallel with the old client behind a flag/route. Emit **ES modules** from the
   start, served from a version-specific path, with a bundle-size report (doc 12).
1. **Bootstrap + env.** The handshake (read pickled `RequestInfo`), build the `AppContext`, mount
   into root.
2. **API client.** The `IO` wrapper over autowire with the full `ResponseWrapper`/error-envelope
   behavior. + `StatusLine` as a global signal.
3. **Router + chrome.** Path router with old-hash absorption (doc 14), `MenuBar`/footer shell, `Page` equivalent
   (a `Route => Resource[IO, dom.Node]`). The page registry resolves routes **asynchronously**
   (`routeName → IO[PageFactory]`), so any feature can later move into a lazily-loaded chunk with
   a one-line change; a failed chunk load goes through the same stale-client → full-reload path as
   a 412 (doc 12).
4. **Read-only viewing.** `ThingPage` display path: `getThingInfo` + `getThingPage`, render the
   server Wikitext HTML (QText) with link-rewriting. No editing yet. This proves the
   server-HTML-display story end to end and is genuinely useful.
5. **Index / Space list / simple pages.** IndexPage, InfoPage, ViewPage, account, etc. — mostly
   data-in, render-out, low interactivity.
6. **Decision point: server-HTML hooking strategy** (problem #1 above). Prototype before committing
   to editing.
7. **Editing.** Input gadgets + auto-save + the Model Designer. The big one; depends on #6 and on
   the tag-autocomplete replacement.
8. **The rest, by area:** conversations, security/sharing, history, search, notifications,
   publication, apps, photos (upload), admin, console.

Each milestone should be independently demoable in the parallel client.

9. **Fast-follow, *after* the Calico client is complete and released (and the old client
   retired): modernize the UI component layer.** Replace the EOL **Bootstrap 3** with either a
   current Bootstrap (5.x) or possibly a different CSS framework such as **Bulma**. Explicitly *not*
   part of the rewrite itself — the rewrite keeps BS3 so the two clients look the same and we're
   only changing one big thing at a time. Details deliberately deferred; things to keep in mind:
   - Bootstrap classes aren't only in client code: **server-rendered HTML** (QL/Wikitext output,
     edit controls, Twirl pages) and possibly users' own Space content carry them too, so this
     touches the server and needs a look at what user content depends on. Doing it after the old
     client is gone means only one client has to agree with the server's markup.
   - **Cheap prep during the rewrite:** keep Bootstrap knowledge in the new client centralized
     (a small set of Calico helpers for modal/alert/tabs/buttons/grid, rather than raw `"btn
     btn-primary"` strings scattered across pages), so the swap later is mostly a one-module change.
   - Bulma is CSS-only (no JS), which fits Calico well — the JS-driven BS3 widgets (modal, tabs,
     popover, carousel) will already have become Calico components by then.

---

## Isolation strategy (the overriding constraint)

Per the project principle (see README), the priority is **confidence that the new client doesn't
break the old one.** Server-side changes and surgical existing-client changes *are* allowed, but
only in service of isolation. Concrete posture for this effort:

- **Additive-first on the server.** When the new client needs something (e.g. a shared `propPath`
  builder, a new endpoint), prefer adding *new* shared code/endpoints the old client simply ignores,
  over modifying behavior the old client relies on. A new shared helper that *both* clients then
  call is the ideal move: it removes a duplicated contract (a drift risk) rather than adding one.
- **Existing-client touches must be surgical and flagged.** The best kind is "extract a hardcoded
  constant/format into shared code and have the old client read it" — pure refactor, no behavior
  change, reviewable in isolation. Avoid anything that alters old-client runtime behavior.
- **Hard separation of build + runtime.** Separate sbt project, separate compiled JS artifact,
  separate URL route / feature flag, so the two never share mutable state and can't interfere at
  runtime. The shared layer (`querkiSharedJs`, autowire traits, upickle models) is the *only*
  intended coupling, and it's compile-time and read-only from both sides.
- **`propPath` is the canonical example.** Today `Editing.propPath` (`v-<propId>-<thingId>`)
  duplicates the server's `FieldIds` format with no shared definition (see doc 05). The
  isolation-friendly fix is to lift that format into shared code (`querkiShared`) and have *both*
  the server and the old client call it — turning a silent drift risk into a single source of truth,
  while the new client reuses it for free. That's a modest, additive, confidence-increasing change
  of exactly the kind now sanctioned.

## Open questions to resolve with the user before/while planning implementation
- Keep the exact Twirl bootstrap contract, or define a fresh entry page for the new client?
- Server-HTML hooking: pursue the hybrid (client-renders-interactive) direction, or preserve the
  hook model initially to minimize server coupling?
- Bootstrap 3 + jQuery: confirm "keep transitionally, retire feature-by-feature" is the intended
  posture (vs. a clean-CSS rewrite up front). *(Bootstrap: **answered 2026-12-07** — keep BS3
  through the rewrite; modernizing to BS5 or Bulma is a post-release fast-follow, milestone 9.)*
- How much should the new client honor the existing functional-test DOM contracts
  (`#_pageRendered`, `_spaceLink`, ids/classes the Selenium tests assert), vs. rewriting those tests
  alongside?
- Naming/placement of the new sbt project and its URL route for parallel deployment.
- Lazy-loaded module splitting: confirm the seams-from-day-one + "admin first, measure before
  further splits" posture (doc 12, "Decisions to confirm"). Note that ES-module output means the
  new client needs its own entry-page contract, which bears on the bootstrap question above.
- For shared contracts currently duplicated (like `propPath`): lift into `querkiShared` now (so the
  old client de-risks too), or only as each feature is ported? (Leaning: lift opportunistically when
  we touch the area, since it's additive and reduces drift.)
