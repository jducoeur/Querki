# New Querki Client — Planning Workspace

This directory is the planning workspace for **rewriting the Querki Scala.js client** (currently
in `querki/scalajs/`) using the Typelevel **Calico** framework
(https://github.com/armanbilge/calico).

## Goals & Constraints (from the project brief)

**Overriding principle — isolation for confidence.** The real goal is to **isolate the new client
code as much as is practical, so we can be highly confident we are not breaking the existing client
as we build the new one.** "Don't change the server / don't touch the old client" is a *means* to
that end, not the end itself. Modest, focused server-side changes — and even extremely careful,
surgical changes to the existing client — are acceptable *when they serve the isolation goal* (e.g.
moving a hardcoded contract into shared code that both clients then read, so neither can silently
drift). The bar is: change should make the two clients *more* independent and the blast radius
*smaller*, never the reverse. When in doubt, prefer additive/shared changes over edits to existing
client behavior, and call out any existing-client touch explicitly so it can be reviewed for
regression risk.

- **Parallel build, not in-place.** The existing client (`querki/scalajs/`, sbt project
  `querkiClient`) keeps shipping. The new client is a *separate* sbt sub-project, built alongside
  it. We avoid changing the existing client; where a change there genuinely helps isolation, it
  must be small, deliberate, and flagged.
- **Same server APIs by default.** The new client talks to the same Play/autowire endpoints and the
  same shared API traits (`scala/shared/.../*Functions.scala`). Server changes are not the plan, but
  are permitted when **modest and focused** — favor *additive* changes (new shared helpers/endpoints
  the old client can ignore) over changes to existing behavior the old client depends on.
- **Same UI widget libraries / facades** where reasonable (Bootstrap, jQuery facades, etc.), at
  least initially.
- **Then modernize the UI layer as a fast-follow.** Once the Calico client is working and released,
  replace the antiquated Bootstrap 3 with a current Bootstrap or possibly Bulma. Not part of the
  rewrite proper; details TBD (doc 04, milestone 9).
- **Throw away the homebrew framework**: the `Gadgets` library (`org.querki.gadgets.*`), the
  `squery` helpers, the Scala.Rx-based reactivity, and the custom client-side `Ecology`. Calico +
  Cats Effect + fs2 + Signal replaces all of that.
- **Built in Scala 3** (the server stays on 2.x for now; the greenfield client is where the 3
  migration begins). See doc 09 for the plan and the shared-code complications.
- **Tested via scenario testing** (the owner's preferred style) with nuanced 100% coverage. See
  doc 10 and the philosophy reference.
- This is a **multi-week / multi-month, incremental** effort.

## Document Index

| File | Contents |
|------|----------|
| [01-architecture.md](01-architecture.md) | How the current client works: bootstrap, Ecology, page lifecycle, the Gadget framework, the comm/API layer, the reactive (Scala.Rx) model. The "engine room." |
| [02-feature-inventory.md](02-feature-inventory.md) | Every major feature area (by package), what it does, its pages/gadgets, and the API calls it makes. The "what does it do." |
| [03-dependencies.md](03-dependencies.md) | External libraries, JS facades, `jsDependencies`, and which are dead/unmaintained. What we keep vs. drop. |
| [04-calico-mapping.md](04-calico-mapping.md) | First-pass thinking about how current concepts map onto Calico/Cats-Effect, open questions, and a possible step ordering. This is the bridge to the eventual implementation plan. |
| [05-editing-deep-dive.md](05-editing-deep-dive.md) | Full deep-dive on the `editing` package (Model Designer, Advanced Editor, instance editors, property creation, per-field auto-save). The first per-package deep dive; template for the rest. |
| [06-security-deep-dive.md](06-security-deep-dive.md) | Full deep-dive on the `security` package (per-Thing permission grid, sharing hub, members, invitations, custom roles, shareable links) and its reusable `Saveables`/`ItemList` abstractions. |
| [07-photos-deep-dive.md](07-photos-deep-dive.md) | Full deep-dive on the `photos` package (upload, thumbnails, full-size view, carousel). The one feature that bypasses autowire (raw streaming upload) and carries the heaviest dead-JS dependency cluster. |
| [08-remaining-features-deep-dive.md](08-remaining-features-deep-dive.md) | Consolidated deep-dive on the remaining smaller packages (conversations, notifications, search, console, history, publication, apps, identity+skilllevel, admin, email) + the cross-cutting `datamodel` helper. Includes a **cross-cutting patterns** section (dialogs, the non-autowire cluster, composable page-workflows, polling, shared client state) that matters for the whole rewrite. |
| [09-scala3-and-shared-code.md](09-scala3-and-shared-code.md) | The plan to build the new client in **Scala 3**, the JVM/2.13/3 interop facts, the recommended incremental path (2.13 stepping-stone → cross-build shared to 3), and the complications — chiefly **autowire** (Scala-2-only RPC) and upickle pickler derivation across the version boundary. |
| [10-testing-strategy.md](10-testing-strategy.md) | The **scenario-testing** harness design: the headline finding that a **browser-free jsdom** harness is feasible; how to "stand up the engine once" across the JVM/JS boundary (real-engine vs emulator); the `StateT[IO, UiState, A]` DSL echoing the server mid-tests; determinism/seams; and scoverage-clamped-to-100. |
| [11-coding-style.md](11-coding-style.md) | Scala 3 **coding style** for the new client: the community "Common Scala Style Recommendation" ("use fewer braces, not no braces") + the owner's nuance — **braceless only for short clauses (≤~5 lines), braces beyond**. Plus carry-over repo conventions and scalafmt implications. |
| [12-module-splitting.md](12-module-splitting.md) | **Lazy-loaded Scala.js modules**: how code splitting works (`js.dynamicImport`, ES-module output), honest sizing, audience-based chunk candidates (core / edit / design / sharing / admin / photos-upload), the seams to build in from milestone 0 (async page registry, versioned chunk paths + stale-chunk→reload, bundle report), and why sbt sub-projects are a separate question. |
| [13-implementation-plan.md](13-implementation-plan.md) | **The phased implementation plan** (draft): phase 0 shared-code prep for Scala 3 → skeleton/module-splitting proof of concept → foundations (handshake, RPC, API client, scenario harness) → app shell → identity + read-only viewing (first dogfood) → server-HTML decision → editing → owner features → admin/remainder → cutover → BS3 fast-follow. Includes the decision-blocks-phase table and main risks. |
| [14-url-scheme-and-routing.md](14-url-scheme-and-routing.md) | **URL scheme and routing** (decided 2026-12-12): the new client at `/u2/` with path-based routing instead of `#!` hashes, automatic absorption of old hash URLs, forwarding through beta → opt-out → move into `/u/`, how relative content links and server endpoints fit, and the router-library assessment (frontroute vs. `calico.router` vs. hand-rolled). |
| [reference-philosophy-of-testing.md](../reference-philosophy-of-testing.md) | Condensed summary of the owner's 8-part "A Philosophy of Testing" Medium series — the authoritative intent behind the testing approach (scenario tests, nuanced 100%, determinism, code-for-testing). **Lives in `planning/` (parent dir), not `newclient/`** — it's a general long-term reference for the whole app, not specific to the rewrite. |

(Docs 01–04 cover the whole client at survey depth. Docs 05–08 are the per-package deep dives.
Docs 09–10 + the philosophy reference cover language choice and testing.
**All feature packages are now covered.** What remains undocumented is the framework/display layer
itself — the reusable `display` gadgets and the `org.querki.gadgets`/`squery` libraries — which
docs 01/03 already describe at the level needed, since they're being *replaced* wholesale rather
than ported.)

## Status / Progress Log

Keep this updated so work can resume after a quota refresh.

- **2026-06-13** — Initial inventory pass. Read the full client framework core (bootstrap,
  Ecology, Page/PageManager, Gadgets/ManagedFrag/GadgetRef, comm/autowire layer, InputGadgets,
  DataAccess) and surveyed all feature packages by census. Wrote docs 01–04. The architecture and
  dependency docs are based on close reading; the per-feature API-call lists in doc 02 are based on
  directory census + spot reading and should be verified against each `*Functions` trait when we
  actually implement that area.
- **2026-06-18** — Deep dive on the `editing` package: read all 17 files + the `EditFunctions`
  trait closely, wrote doc 05. (Planning dir is now under `querki/`.) Also clarified the project's
  overriding principle (isolation for confidence; modest server + surgical old-client changes are
  OK) across docs 04/05 and README.
- **2026-06-18** — Deep dive on the `security` package: read all 16 files + the `SecurityFunctions`
  trait, wrote doc 06. Surfaced the reusable `Saveables`/`ItemList` abstractions, the
  value/custom/inherit permission model, and the Manifest/MarcoPolo + `_getCollaborators` legacy
  dependencies.
- **2026-06-18** — Deep dive on the `photos` package: read all 6 files + the `fileupload` facade +
  the server `PhotoController`, wrote doc 07. Key findings: photos is the *only* feature bypassing
  autowire (raw streaming POST to `_photoUpload`, returns pickled `Wikitext`); client-side resize is
  disabled, so the `load-image`/`canvas-to-blob` deps are likely dead and droppable; the whole
  blueimp jQuery-File-Upload chain needs replacing with File API + fetch/XHR.
- **2026-06-18** — Deep dive on **all remaining feature packages** in one pass (conversations,
  notifications, search, console, history, publication, apps, identity+skilllevel, admin, email,
  datamodel): read the files + relevant shared traits, wrote doc 08. The standout output is the
  **cross-cutting patterns** section (§12): pervasive confirmation dialogs (need a Calico modal
  early); a *cluster of non-autowire raw-AJAX endpoints* (login/signup/invite/photos/collaborators);
  composable page-as-a-step workflows via Promise→IO; polling (not push) for live updates; and the
  cross-cutting client state (UserAccess/SkillLevel/History/Notifications) that should become shared
  Signals. **All feature packages are now deep-dived.**

### Known follow-ups / things not yet deeply read
- ~~The `editing` package~~ — **done** (doc 05).
- ~~The `security` package~~ — **done** (doc 06).
- ~~The `photos` package~~ — **done** (doc 07).
- ~~The remaining feature packages~~ — **done** (doc 08).
- The functional-test expectations (`scalajvm/test/.../functional/`) encode a lot of DOM-id
  contracts (`_pageRendered`, `_spaceLink`, etc.) the current client satisfies; the new client may
  need to honor some of these or the tests get rewritten.
- **2026-06-18** — Added the **Scala 3** plan (doc 09) and the **testing strategy** (doc 10), plus a
  reference summary of the owner's "A Philosophy of Testing" series. Key outcomes: (1) the new client
  will be Scala 3 — the dominant complication is **autowire being Scala-2-only** (recommend a bespoke
  Scala-3 RPC matching autowire's wire format to stay isolated; sloth as the later unifying option),
  preceded by a 2.13 stepping-stone for shared+server; (2) a **browser-free jsdom** scenario harness
  is feasible (Calico mounts into jsdom; munit-cats-effect drives it as `IO`), with a thin
  headless-browser tier reserved only for real-geometry cases; (3) "engine once" = boot the real
  engine in a sibling JVM and drive the JS client over loopback (recommended over a server emulator,
  but build the transport seam either way); scoverage clamped to 100 with disciplined `$COVERAGE-OFF$`.
- **2026-06-18** — Added the **Scala 3 coding-style** guidelines (doc 11): community "Common Scala
  Style Recommendation" ("use fewer braces, not no braces") + the owner's nuance that braceless is
  for short clauses only (≤~5 lines), braces beyond. Noted scalafmt can't enforce the line-count
  nuance, so keep it a human convention.
- **2026-12-07** — Resumed the effort in a new thread. Added an end-of-project todo: after the
  Calico client ships, fast-follow with a UI-framework modernization (Bootstrap 3 → current
  Bootstrap or Bulma). Recorded in docs 03/04 (milestone 9) and the goals above.
- **2026-12-07** — Considered splitting the client into lazily-loaded Scala.js modules; wrote doc
  12. Conclusion: build the seams in from milestone 0 (they're cheap now, painful later), split
  coarsely by audience at route boundaries (admin first), and measure before splitting further.
  Folded into doc 04's milestones 0/1/3.
- **2026-12-07** — User confirmed doc 12's posture (seams from day one; admin as the only initial
  split). Drafted the **implementation plan** (doc 13). While checking the build, found that the
  **2.13 stepping-stone is already done** (Scala 2.13.18, sbt 1.10.11, Scala.js 1.20.2, scoverage
  in the build), so phase 0 is now just getting the shared code ready for a Scala 3 build:
  parser-combinators 2.x, `-Xsource:3`, a Scala 3 JS-only shared project, `macroRW` porting, and
  wire-compat golden tests.
- **2026-12-12** — User settled doc 10's open testing decisions:
  - Use the real engine (Option A) wherever reasonable.
  - Don't share setup code with the JVM mid-tests. Mirror names and patterns when convenient, to ease a refactor once the backend is on Scala 3.
  - jsdom first. The headless-browser tier is deferred; it's eventually wanted for the imported JS libraries.
  - Fresh `data-test-*` selectors. Flag any hook that reaches beyond the new client (server-generated HTML, shared code, Twirl).
  
  Recorded in docs 10 and 13.
- **2026-12-12** — Doc 13 phase 0.3 decided: the Scala 3 shared build is a separate project
  (`querkiShared3Js`) over the same sources, not sbt-projectmatrix.
- **2026-12-12** — Phase 1.3 decided:
  - The new client lives at `/u2/` alongside `/u/`, with modern path-based routing instead of `#!` hashes.
  - It moves into `/u/` when the old client is removed.
  - The beta goes opt-in → opt-out → removal.

  Old hash URLs are absorbed in the client (phase 3.1) and forwarded by a redirect during the beta. Wrote doc 14 and updated docs 13, 04 and 10. Findings:
  - The server already half-uses path URLs (`thingRedirect`, `LinksEcot.thingUrl`).
  - Relative links in content get hashified by the shared JS `MainDecorator`, which `querkiShared3Js` must exclude.
  - frontroute's Calico line looks stale, so the router library is a phase 3 timebox.
- **2026-12-12** — Phase 1 follow-ups:
  - frontroute isn't a priority.
  - `/c2/` is tentatively accepted for space-less pages.
  - `/u2/` access: open while it's skeletal. From about phase 3 it's gated by a per-account flag that an admin sets with a new Console command (new doc 13 step 3.7). That flag will probably double as the phase 9.2 opt-in.
  - Decided where the flag is stored: in the `UserSession` persisted `UserState`, alongside Skill Level. It's a new event plus a new tagged field. Verify that adding a field is safe with Kryo before implementing.
- **2026-12-12** — Phase 4 accepted as written. Phase 5 decided:
  - **Approach (a)**: hook the server-rendered edit controls, staying close to the current architecture and reworking it later.
  - **Editing is its own lazy chunk.** It is never loaded for Anonymous, which is read-only.

  So phase 5 became a proof of (a) plus lazy hook-up from viewed pages, rather than a bake-off.

  Also recorded a post-project follow-up (doc 13, phase 11): real QL/QText editor support with distinct syntax coloring. That means Large Text and Function controls get parity only in this project.
- **2026-12-12** — Phase 6 review:
  - Drag-and-drop reorder is deferred until we get there (possibly both approaches side by side; mild lean to hand-rolled if it makes a good Calico abstraction).
  - New doc 13 rule 8: evaluate each imported JS library when we reach it, and keep it if that's easy. Otherwise build our own Calico components at parity-or-better. Reinventing is more acceptable than it was in July.
  - New rule 9: library-like code lives under `org.querki.*`, as an open-source candidate under a freer license, in a sub-namespace distinct from the old client's `org.querki` packages.

  Updated doc 03 accordingly.
- **2026-12-12** — Phases 7 and 8 accepted as written.
- **2026-12-12** — Phase 9: users switch UIs through a new user-menu item next to the skill-level choice, in both the old and new clients. The plan stores the user's explicit choice (none / old / new) in `UserState`, with the default for "none" coming from server config. So the opt-in → opt-out flip is a config change, and an explicit "old" survives it. The old-client menu item is a deliberate, surgical exception to the isolation rule.
- **2026-12-12** — User approved the plan and opened the `client2` branch. **Phase 0 implemented** (details in doc 13's phase 0 *Outcome* notes):
  - New `querkiShared3Js` project (`scala/js3`, Scala 3.3.7 + Scala.js) compiles all the shared code.
  - `-Xsource:3` is on for the 2.13 shared build. Fixes: postfix parser ops, three override types, and two `@nowarn`s.
  - `TID`/`TOID` got hand-written picklers. They were the only `macroRW` sites Scala 3 couldn't derive.
  - `inline` renamed to `inlineText`.
  - New `scala/golden` munit suites run on both builds and agree: 24 wire-format cases captured from 2.13 before any pickler change, plus 13 QText-rendering cases. They're part of `utst` now.
  - **Deviation:** the server and old client stay on parser-combinators 1.1.2, because Play 2.8/anorm/ssl-config pin it. Only the Scala 3 build uses 2.4.0, and the QText golden tests guard the split. As a result, phase 0 needs no server release.
  - The autowire `Request` golden case moves to phase 2.3.
- **2026-12-13** — **Phase 1 implemented**, apart from coverage and the Docker/Test check. Details
  are in doc 13's phase 1 *Outcome* notes.
  - New `querkiClient2` (`client2/`, package `querki.ui`): a Calico hello page at `/u2/…` and
    `/c2/…`, served from a build-versioned asset directory.
  - A stub admin page is lazily loaded from its own chunk via `js.dynamicImport`, and load failure
    is catchable.
  - Four jsdom tests run in `utst`, on plain Node, installing jsdom themselves.
  - `bundleReport` shows sizes and fails if a feature package is loaded up front: 311 KB gzipped up
    front, against the old client's 386 KB.
  - **Open, needs a decision: coverage.** sbt-scoverage on Scala 3 doesn't work for Scala.js (link
    failure, plus a compiler crash on `js.dynamicImport`), so it's off for now. Options:
    - (a) **V8's own coverage**: Node's `NODE_V8_COVERAGE`, mapped back to the Scala sources
      through the linker's source maps, e.g. with `c8`. It works today, measures what actually ran,
      and gives line and branch numbers per Scala file. It's a modest tooling job.
    - (b) Wait for Scala 3 / Scala.js coverage support upstream. There's no timeline, and the 100%
      goal is blocked meanwhile.
    - (c) Cover the client's logic by keeping it in plain-Scala code and testing that code on the JVM.
      That only reaches non-DOM code, and fights the scenario-test approach.
  - **Later the same day:** checked in local Docker after bumping `appV` to 3.0.2.0-SNAPSHOT. The
    first build after the bump failed: naming the linker's output directory after the version
    defeated the linker's up-to-date check. Now the version goes only into the served path,
    `/assets/client2/<appV>/`. The hello page, the lazy chunk and the routes all work in the image.
  - The Test deploy was skipped by choice: the skeleton doesn't show enough to be worth deploying.
  - Node is pinned to 26 (LTS) in `mise.toml`, replacing an arbitrary Homebrew Node 25 (non-LTS,
    end of life). jsdom has moved up to 31.x, the current line.
- **Next natural step:** the owner's code-read and commit, then phase 2, continuing on
  3.0.2.0-SNAPSHOT. Coverage is still to be decided.
