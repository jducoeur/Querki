# Splitting the New Client into Lazily-Loaded Modules

Question raised 2026-12-07: should the new client be split into Scala.js modules from the start, so
features that only some users need (Advanced…, Admin, Publishing, …) aren't downloaded by everyone?

**Short answer:** yes, but in a measured way. **Build the ability in from day one** (ES-module
output, a page registry that can load pages asynchronously, and versioned chunk serving). These are
cheap now and painful to add later. **Split off only a handful of coarse, audience-based chunks**,
and only once we can measure that a split is worth it. Don't split per package.

## Two different meanings of "module" (keep them apart)

1. **sbt sub-projects** give compile-time modularity: build boundaries and compile times. They do
   *not* affect what gets downloaded. All sub-projects link into the same output.
2. **Scala.js output modules** give runtime code splitting: what the browser downloads, and when.
   The **linker** decides this from entry points, `js.dynamicImport` boundaries and the
   `ModuleSplitStyle`, regardless of how the sbt projects are laid out.

This doc is mainly about (2). For (1), see the end.

## How Scala.js code splitting works (the facts that matter)

- Requires **ES-module (or CommonJS) output**, not the classic single-script `NoModule` the old
  client uses, plus `fastLinkJS`/`fullLinkJS`, which emit a directory of `.js` files.
- **`js.dynamicImport { … }`** (Scala.js 1.4+) marks a lazy-load boundary. The linker moves code
  that is reachable *only* through that boundary into a separate chunk, and the call returns a
  `js.Promise` that resolves once the chunk is loaded. In CE terms: `IO.fromPromise(IO(js.dynamicImport(…)))`.
- Splitting happens **at class granularity, by reachability**. If anything in the core statically
  references a class, that class stays in the core. A careless import from core code into a
  feature silently pulls the feature back into the main chunk. No error, just a bigger bundle.
- `ModuleSplitStyle.FewestModules` (default) makes one chunk per dynamic-import boundary plus
  shared chunks as needed. `SmallestModules` / `SmallModulesFor(pkgs)` is mainly a dev-time
  incremental-reload optimization; it isn't what we want for production.
- **To verify at scaffolding time:** `js.dynamicImport` under the **Scala 3** compiler. The linker
  is shared, but confirm the Scala 3 Scala.js backend supports the construct in the version we
  pin. If it doesn't, the seam below still works; it just links everything into one chunk.

## Is it worth it here? (honest sizing)

- The main chunk will be dominated by the **library stack**: Cats Effect + fs2 + Calico + upickle +
  the shared code (incl. fastparse for QL/Wikitext if the client links it). Every page needs those,
  so splitting can't shrink them.
- Client *feature* code is roughly 13k lines today (doc 01 census). The rarely-used parts are a
  real share of it: editing/Model Designer (~2k), security/sharing (~1.8k), plus apps, admin,
  history, publication, console, import. So splitting off "builder" and "admin" tooling plausibly
  cuts a meaningful fraction of the *feature* code, but a smaller fraction of the *total*.
- Most of Querki's page views are **people reading Spaces**, often not even members. They need
  the viewer and nothing else. That population is the one that benefits, and it's also the one
  most sensitive to first-load time (public/shared Spaces, invitees arriving cold).

So the payoff is real but moderate. That argues for **cheap infrastructure now, few splits, and
measurement**, not an elaborate module graph.

## Recommended granularity: split by *audience*, at *page/route* boundaries

A good split point has all of these:
- **A distinct population that never needs it** (or rarely does).
- **Reached through navigation or an explicit action**, not rendered inline on common pages.
  A page route is the ideal boundary, because there's already an async load there.
- **Enough code, or heavy third-party JS, to be worth a round trip.**

Candidate chunks (provisional, to be confirmed by measurement):

| Chunk | Contents | Who needs it |
|---|---|---|
| **core** (main) | bootstrap/env, API client, router + chrome, ThingPage/QText viewing, index/space list, login/signup/TOS, notifications bell, search, dialog component, StatusLine | everyone |
| **edit** | instance editing / input gadgets / auto-save, `_createAndEdit` | members who edit content (*see caveat below*) |
| **design** | Model Designer, `_advanced`, property creation, apps (extract/add), history/undelete, import/export, console, `_explore` | Space owners/builders |
| **sharing** | security/sharing/roles/invitations, publication | Space owners |
| **admin** | admin pages, space timing, user management | site operators only |
| **photos-upload** | upload control + its replacement upload/resize code | editors of photo properties |

Caveats and judgment calls:
- **Edit may belong in core.** Querki edit controls arrive in server-rendered HTML (doc 04, hard
  problem #1). If a viewed page can contain live edit controls, the edit code is needed "inline"
  and lazy-loading it means hooking up controls after a chunk fetch. That's workable (render
  disabled/plain, then enable), but it's subtle. *Decided 2026-12-12 in favor of a lazy edit
  chunk (decision 3).*
- **Shared reuse pulls code into core.** Doc 08 §12.9 notes editing infra and security
  `OnePerm`/`LevelMap` are reused by several "small" packages. Anything core touches statically
  lands in core. That's fine; just know it when reading bundle reports.
- **Fewer, coarser chunks beat many fine ones.** Each chunk is a request plus a latency hit at
  navigation time. "design" and "sharing" could reasonably be merged into one "owner" chunk.
- **Admin is a candidate to split even before measuring**: tiny audience, zero downside. (Doc 08
  §13 even floated it as a separate app; a lazy chunk gets most of that benefit for free.)
- **Third-party JS can be lazy too.** Libraries only a split feature uses (e.g. whatever replaces
  jstree, for apps) can be loaded with that chunk instead of in the global script tags.

## What to build in from the outset (the cheap, hard-to-retrofit part)

1. **ES-module output** in the new sbt project from day one (`ModuleKind.ESModule`,
   `fullLinkJS`). The entry page loads it with `<script type="module">`. This settles part of doc
   04's open "bootstrap handshake" question: the new client needs its own entry page/script
   contract anyway, and doesn't need the old `@JSExport` + `QuerkiClient.start()` dance. Legacy
   globals (jQuery, Bootstrap 3 JS) are still plain script tags loaded first; facades keep using
   `@JSGlobal`.
2. **An async page registry.** The router resolves `routeName → IO[PageFactory]`, not a direct
   factory. Core pages return `IO.pure(factory)`; a split feature returns
   `IO.fromPromise(IO(js.dynamicImport(DesignPages.factory)))`. Pages already load asynchronously
   (they fetch from the server), so the router cost is nil, and moving a feature in or out of a
   chunk becomes a one-line change at the registration site. The same pattern applies to
   non-page entry points (e.g. "open the sharing dialog" from a menu): go through a small
   lazy-feature accessor, never a direct reference.
3. **Feature packages don't get referenced from core.** Convention: core packages never import
   from feature packages. Features are reached only through the registry/accessors in (2). The
   linker won't complain if someone breaks this, so back it with a check (below).
4. **Versioned chunk URLs plus the stale-client path.** Two real gotchas:
   - **Chunks from different builds are incompatible.** If a user has the old main chunk loaded
     and we deploy, a later lazy load must not fetch the *new* chunk. Serve the linker output
     from a **version-specific path** (e.g. `/assets/client2/<appV>/…`), so the main chunk's
     relative imports always resolve within its own build.
   - **The old build's chunks are gone after a deploy** (new container). So a failed dynamic
     import must be treated as "client is stale" → full reload. That's exactly the existing
     **412 → `fullReload()`** behavior (doc 01 §7b), so route both through the same handler.
   - The `digest` asset stage renames files with hashes but doesn't rewrite the linker's
     inter-chunk `import` statements. The versioned directory sidesteps that. Check how the
     pipeline treats the new client's output dir when scaffolding.
5. **A bundle-size report** in the build (main chunk size, and which feature packages ended up in
   it). This is the "measure before splitting" tool and the guard for (3). It's cheap and turns a
   silent regression into a visible number.

## Testing implications (doc 10)

- jsdom/Node scenario tests can link with the same splitting; dynamic `import()` works in Node.
  If the jsdom env proves awkward with ES modules, link tests as **CommonJS**, which also
  supports `js.dynamicImport`. The lazy-load path is then exercised for real in every scenario
  that navigates into a split feature.
- Add one scenario for the **stale-chunk failure → full reload** path, via the transport/loader
  seam (a loader that fails on demand), so the 100%-coverage goal covers it deterministically.

## sbt sub-projects (compile-time modularity)

Not needed for code splitting. Recommendation: **start with a single new-client sbt project**
with package discipline (core vs. feature packages) and the bundle check above. Consider splitting
into `client2-core` + feature sub-projects later only if compile times or boundary enforcement
start to hurt. A core project that *cannot* depend on feature projects is the strongest
enforcement of rule (3). Revisit at the editing milestone, when the codebase gets big enough to
tell.

## Decisions to confirm

1. ~~Build in the seams (ES modules, async registry, versioned chunk paths, bundle report) from
   milestone 0?~~ **Confirmed 2026-12-07.**
2. ~~Split **admin** right away, and defer other splits until measured?~~ **Confirmed 2026-12-07**
   ("a clean proof of concept, without over-committing").
3. ~~Edit in core or its own chunk?~~ **Decided 2026-12-12: its own lazy chunk.** Ordinary
   pages *can* contain editable fields, but that's unusual, and Anonymous users are read-only and
   must never get them. So most Querki users never need the edit code. See the caveat above for
   what that implies: when viewed content contains server-rendered edit controls (and the user
   isn't Anonymous), the page shows them plain or disabled, loads the edit chunk, then hooks
   them. Anonymous sessions never trigger the load.
4. One owner chunk or separate design/sharing chunks: decide from bundle numbers.
