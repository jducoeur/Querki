# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What Querki Is

Querki is a cloud-hosted, "small data" platform — think of it as "what a wiki is to a static website, Rails is to Querki." Users build tiny, structured, data-centric apps (shopping lists, club rosters, cookbooks, inventories) without programming. The live product runs at https://querki.net. Public help lives at https://www.querki.net/help/; the "raw" rendering of a page (useful for reading outside the SPA) is available at `https://querki.net/raw/:userName/:spaceId/:thingId` — e.g. the docs home is `https://querki.net/raw/systemUser/documentation/.3y2848u`.

## Repository Layout

This is a single sbt multi-project build; **all sbt commands must be run from `./querki/`**, not the repo root. Top-level files outside `querki/` are historical (`Querki.tdl`, `Graphics/`, `test_system_template.sql`).

Inside `querki/`:

- `scalajvm/` — Play 2.8 server (project `querkiServer`). Source in `app/`, tests in `test/`, config in `conf/`.
- `scalajs/` — Scala.js browser client (project `querkiClient`). Compiles to JS that the Play server serves.
- `client2/` — the **new** client being built alongside it (project `querkiClient2`): Scala 3 + Calico, package `querki.ui`, ES-module output with lazily-loaded chunks, served at `/u2/...` and `/c2/...` by `Client2Controller`. It has its own `.scalafmt.conf` (scalafmt 3, Scala 3 dialect). Its tests run on Node with jsdom from npm. Node is pinned to the 26 LTS line in `mise.toml`, so run `mise install` and then `mise run client-npm` once. `mise run bundle-report` shows chunk sizes and fails if a lazily-loaded feature package ends up in what's loaded up front.
- `scala/` — sbt-crossproject `querkiShared` with `shared/`, `jvm/`, `js/` source roots. Anything needed on both sides (client ↔ server API traits, QL text parser, data models like `OID`, `Kind`, `Wikitext`) lives here.
  - **These sources are also compiled by Scala 3**: project `querkiShared3Js` (`scala/js3/`, Scala.js) reads `shared/` and `js/` for the new Calico client. Shared code must therefore compile under both Scala 2.13 and Scala 3. `-Xsource:3` is on for the 2.13 build to flag incompatibilities.
  - `scala/golden/` holds munit wire-format and QText-rendering golden tests, run on both builds. Never "fix" a failing golden test by editing its expectation. A failure means the server and the new client disagree on the wire.
- `project/` — sbt plugins and build meta. sbt version is pinned in `project/build.properties` (1.10.11).
- `mise-tasks/` + `scripts/release-lib.sh` + `mise.toml` — the build / run / release / deploy tasks (see below).
- `local/` — `docker-compose.yml` for local infrastructure: Cassandra 4.1 plus ministack (a local AWS Secrets Manager emulator).
- `planning/` — planning docs, one subdirectory per effort (e.g. `newclient/` for the Calico client rewrite, `mysql8/` for the MySQL 8.4 upgrade), plus `reference-philosophy-of-testing.md`.
- `.claude/skills/` — the `querki-local`, `querki-release` and `querki-prod` skills.
- `Building and Deploying Querki.md`, `Running Querki Locally.md` — the human-facing how-tos.

Current versions: Scala `2.13.18`, Akka `2.6.21`, Play `2.8.22`, Scala.js `1.20.2`, `akka-persistence-cassandra` `1.0.1`. Target JDK is **Java 11** (`eclipse-temurin:11-jre-jammy` in Docker; `corretto-11` via mise locally). MySQL is **8.4** (RDS in Test and Prod). Many dependency versions are constrained by transitive dependencies, and `TODO` comments in `build.sbt` record what blocks each upgrade — treat version bumps as non-trivial, and step through them incrementally.

## Secrets: Files to Never Read

**Never read secrets or credentials files.** They are denied in `querki/.claude/settings.json`, and that deny list is the source of truth:

- `querki/localsecrets.conf`, `querki/localsecrets.cass3.conf`, `querki/localsecrets.cass4.conf` — contain real secrets
- `querki/aws_creds`, and `~/.aws/credentials`
- Don't fetch secret values from AWS Secrets Manager either (`aws secretsmanager get-secret-value`).

Being in `.gitignore` does *not* make a file off-limits. Most ignored files are generated output or local scratch, and those are fine to read when useful. That includes:
- `target/`, for example the full test logs that `mise run utst` / `ftst` write to `target/test-logs/`;
- `logs/`;
- local persistence data (`querki/journal/`, `querki/snapshots/`, `testdb/`, `*.db`);
- personal sbt files (`local.sbt` and the like).

`querki/tmp/` is where the user typically drops scratch files for a debugging session — boot logs, CloudWatch exports (e.g. `LoadGoodSpace.txt`, `LoadBadSpace.txt`, `bootlog.txt`). Those *are* fine to read when the user points at them; just treat them as throwaways and don't refer back to them in later sessions.

## Build, Run, Test

All from `./querki/`:

- `sbt compile` — builds server + client + shared together. The `querkiServer` project `.aggregate`s the Scala.js client, so a plain `compile` in `querkiServer` builds everything.
- `sbt utst` — **unit tests** (command alias). Runs the shared golden tests on both builds (`querkiShared/test`, `querkiShared3Js/test` on Node), the new client's jsdom tests (`querkiClient2/test`), then `querkiServer/testOnly` excluding tests tagged `org.scalatest.tags.Slow`. This is the fast, in-process test suite. `mise run utst` wraps it, writing the full log to `target/test-logs/utst.log` and printing just the summary.
- `sbt ftst` — **scenario ("mid") + functional tests** (command alias). Runs only tests tagged `Slow`. Requires `QUERKI_ENV=scenario` (already set via `Test / envVars` in `build.sbt`) and uses `conf/application.test.conf`. `mise run ftst` wraps it the same way.
- Use `sbt -batch <task>` for one-shot invocations.
- **Coverage:** sbt-scoverage is in the build with `coverageFailOnMinimum := true`. The floors (`coverageMinimumStmtTotal` / `coverageMinimumBranchTotal` in `build.sbt`) are currently low and meant to ratchet upward toward 100; the old client's packages are excluded from coverage until the client rewrite. Coverage is switched off for the Scala 3 Scala.js projects (`querkiShared3Js`, `querkiClient2`), because Scala 3's coverage doesn't work on Scala.js; see `planning/newclient/13-implementation-plan.md`, step 1.5.
- `sbt "testOnly querki.foo.BarSpec"` — run a single ScalaTest spec.
- `sbt "testOnly querki.foo.BarSpec -- -z \"some text\""` — run tests whose name contains substring.
- `sbt fmt` / `sbt fmtCheck` — format, or check formatting of, **every** project (command aliases over the sbt-scalafmt plugin). A bare `scalafmtAll` only covers the server and old client, not the shared projects or the new client. **Gotcha:** the root `.scalafmt.conf` has `project.git = true`, so it silently skips files git doesn't track yet; brand-new files aren't formatted until they're `git add`ed. Run `mise run fmt` before handing work back. It runs `fmt` then `fmtCheck` (`--check` runs only the check), and it lists any untracked files the root config skipped. `.scalafmt.conf` pins `version = 2.7.5`, `maxColumn = 120`, sorted imports, and `-Xfatal-warnings` is on in `build.sbt` so warnings break the build.
- **Build / run locally / release / deploy go through mise tasks** (`querki/mise-tasks/`, documented in `Building and Deploying Querki.md` and `Running Querki Locally.md`): `mise run utst | ftst | fmt | image | start | run | stop | logs | status | version | check-version | bump | push | deploy test | deploy prod | promote`; for the new client, `client-test` (just its tests), `bundle-report` and `client-npm` (install jsdom from the lock file; `--update` after changing `package.json`). `logs --errors` shows only error lines. There's also `local-up` / `local-down` (local Cassandra + Secrets Manager) and `awslogin` from `mise.toml`. The version always comes from `appV` in `build.sbt`. Releases go to Elastic Beanstalk via ECR; `deploy` generates the Dockerrun bundle itself (there's no checked-in `Dockerrun.aws.json` any more). Run them as single plain commands (no pipes/chains/redirects) so they match the allow-list. **Prefer a mise task to a bare `sbt` / `node` / `npm`:** tasks get the Java 11 and Node 26 that `mise.toml` pins, while a shell without mise activated may find other versions (Claude's shell does: Java 8, Homebrew Node). A command that's complex or keeps recurring should become a reviewed, checked-in, allow-listed task. The skills `querki-local`, `querki-release` and `querki-prod` (in `querki/.claude/skills/`) drive them. Prefer these over hand-written `sbt docker:*` / `docker` / `aws` commands.

`Global / onLoad` automatically `project querkiServer`s on sbt startup. `Test / parallelExecution := false` is set globally; don't change this lightly — tests share Ecologies and singletons.

### Runtime Environments

The server **will refuse to start without `QUERKI_ENV` set.** `QuerkiEnv` (`querki.system.QuerkiEnv`) reads it and the matching sub-config block is merged on top of the base config (see `QuerkiApplicationLoader.configurationWithEnv`). Values are `local`, `scenario`, `test` and `prod`. Test infrastructure sets `scenario`; `mise run start` / `run` set `local`.

Secrets always come from AWS Secrets Manager (see `querki.system.SecretsLoader`). Locally that's the ministack emulator started by `mise run local-up`, which loads `localsecrets.cass4.conf` into it. `scalajvm/conf/secrets.cass4.conf.template` shows the expected keys for the current Cassandra driver (`secrets.cass3.conf.template` is the old Driver 3 shape).

Locally, only the Querki server runs in Docker. Cassandra runs in Docker via `local/docker-compose.yml`, but **MySQL runs natively on the host Mac** (Homebrew), reached from the container as `host.docker.internal`.

## High-Level Architecture

### Three tiers: Play server, Akka cluster, Scala.js client

The Play server (`scalajvm/`) is both the HTTP front door and the host of an Akka Cluster. Controllers (`app/controllers/`) are thin — `ClientController` is the main one, translating HTTP requests into either page loads (`index`, `space`) or API calls (`apiRequest`, `rawApiRequest`). The SPA client lives in `scalajs/` and is served as compiled JS + a small bootstrapping HTML page. A separate `/raw/:user/:space/:thing` path (handled by `RawController`) renders plain HTML for crawlers and for people who find the SPA inconvenient.

The client and server talk via **autowire** RPC over a single POST endpoint (`_apiRequest`). The shared API traits (`ThingFunctions`, `EditFunctions`, `SecurityFunctions`, `ConversationFunctions`, `PublicationFunctions`, `ImportSpaceFunctions`, `AdminFunctions`, `SearchFunctions`, `HistoryFunctions`, `GraphQLFunctions`, etc.) live in `scala/shared/src/main/scala/querki/*/` — **if you change one, both sides must be touched**. The server implementations (`FooFunctionsImpl`) are in `scalajvm/app/querki/*/` and usually run inside an Akka actor (`UserSpaceSession`) that owns the user's view onto a Space.

There's also a GraphQL endpoint (`/graphql/:user/:space`) and a legacy JSON endpoint, both routed directly via controllers.

### The Ecology pattern (dependency injection)

Querki's DI system is homegrown and central. Read `scala/shared/src/main/scala/querki/ecology/Ecology.scala` and `scalajvm/app/querki/ecology/Ecology.scala` first.

- The **Ecology** is a registry of **Ecots** (formerly "Modules"). An Ecot is a stateless functional unit that can implement `EcologyInterface`s, declare Properties / Types / Collections / Things that get merged into the System Space, and optionally create Actors.
- `QuerkiRoot` (an Actor) creates the `EcologyImpl`, calls `SystemCreator.createAllEcots`, then `ecology.init(...)` which runs topologically based on `initRequires` dependencies.
- **Ecot IDs (`ecotId: Short`) are FOREVER.** They encode into every `OID` (`moid`) that the Ecot creates, and those OIDs are written to user databases. Look at the numbered comments in `SystemCreator.scala` — each Ecot has a permanent number, gaps are preserved intentionally, and removed Ecots leave their number unused. Never renumber, never reuse a number. If an Ecot is removed, comment it out and leave the slot.
- `QuerkiEcot` is the standard base class server-side; `CoreEcot` is used only by `querki.core`. The client side has its own `Ecot` hierarchy in `scalajs/src/main/scala/querki/ecology/`.
- Use `initRequires[querki.foo.Foo]` in the constructor (non-lazy val) for init-time deps; use `interface[querki.foo.Foo]` (often in a `lazy val`) for runtime access.

### Data model (in `models/` and `querki.values`)

- `Thing` is the root of everything (Kind = `Thing`, `Type`, `Property`, `Space`, or `Collection` — see `Kind.scala`).
- `OID` is the globally unique 64-bit ID. `SystemIds.sysId(local)` addresses system-global Things; `EcotIds.moid(local)` addresses per-Ecot Things (upper 16 bits = ecotId, lower 16 bits = local). There is an `oldMoid` bug to be aware of — some legacy OIDs have `ecotId << 16 + localId` with wrong precedence; they're documented in `EcotIds`.
- `SpaceState` is the immutable snapshot of everything in one Space. Most functional code receives a `SpaceState` and returns a new one.
- A `Property` is typed (`PType[T]`) and has a `Collection` (`ExactlyOne`, `Optional`, `QList`, `QSet`). Values are wrapped in `QValue`.

### Spaces, persistence, and clustering

A **Space** (a user-owned collection of Things) is the main unit of live state. Each Space is an Akka Cluster Sharded entity backed by Akka Persistence:

- `SpaceCore[RM[_]]` (in `querki/spaces/SpaceCore.scala`) is the pure/testable core logic, parameterized over a `RequestM` monad so it can run synchronously in unit tests and asynchronously in prod.
- `PersistentSpaceActor` is the real Akka Persistence actor; it journals `SpaceEvent` messages and periodically snapshots (`querki.space.snapshotInterval`, default 100).
- `SpaceRouter` / `SpaceManager` handle addressing and lifecycle.
- The event journal and snapshot store are **Cassandra** (`akka-persistence-cassandra`, using the shaded Datastax driver). MySQL is only used for user accounts, identity, and similar "system" data (`app/querki/db/`, `querki.identity.UserPersistence`).
- `SpaceChangeManager` is the extension point: other Ecots inject `SpacePlugin`s to intercept / add messages into Space processing (see `SpaceCore.pluginReceive`).
- Each Space's Akka Persistence `persistenceId` is `id.toThingId.toString` — i.e. `"."` + the OID, e.g. `.7w4g7wg`. `InPublicationStateCore` uses `inpubstate-.<oid>`, `PublicationCore` uses `publish-.<oid>`, and conversation actors use `conv-<spaceOid>-<thingOid>`. Useful when querying the Cassandra journal directly: `SELECT * FROM <keyspace>.messages WHERE persistence_id = '.<oid>' AND partition_nr = 0;`. If `recoverPersistence` only sees `RecoveryCompleted` (no `SnapshotOffer`, no events) and `SpaceCore` logs `This Space has no events`, the journal returned zero rows for that persistenceId — which is normally a config/keyspace problem, not a code one.

Persisted messages must be marked `UseKryo` and registered via `persistentMessages` on their Ecot (`akka-kryo-serialization` is used, initialized through `querki.persistence.KryoInit`). **Never change a persisted message's shape without an evolution** — the `querki.evolutions` package exists precisely for schema migration of journaled state.

#### akka-persistence-cassandra 0.98 → 1.0.1 config footguns

The build is on `akka-persistence-cassandra` 1.0.1 (with the shaded Datastax Driver 4, `java-driver-core-shaded` 4.6.1); it used to be on 0.98 (Datastax Driver 3), and leftovers of the old configuration style are still around. Two major footguns to be aware of when touching anything persistence-related:

1. **Plugin paths changed.** 0.98 uses top-level config namespaces `cassandra-journal { ... }` and `cassandra-snapshot-store { ... }`; 1.0.1 uses `akka.persistence.cassandra.journal { ... }` and `akka.persistence.cassandra.snapshot { ... }`. `persistence.conf` has been migrated to set `akka.persistence.journal.plugin = "akka.persistence.cassandra.journal"` (and the snapshot equivalent), so the plugin resolves to the 1.0.1 namespace. **Any settings still living under `cassandra-journal { ... }` / `cassandra-snapshot-store { ... }` in `application.conf` (and in production secrets) are silently ignored** — including `keyspace`, `keyspace-autocreate`, `authentication`, etc. As of this writing, `application.conf.template` still uses the old namespaces; that's stale and misleading.
2. **Driver config namespaces changed too.** Driver 3 reads `cassandra-journal.contact-points = [...]`; Driver 4 reads `datastax-java-driver.basic.contact-points = [...]` and `datastax-java-driver.basic.load-balancing-policy.local-datacenter = "..."`. The two are mutually unintelligible — a Driver 4 binary with only Driver 3 config falls back to its built-in default of `127.0.0.1:9042`, which from inside the Querki Docker container resolves to nothing.

When debugging "old Spaces don't load but new ones do" or "half-broken Space" symptoms after an upgrade, the first thing to check is whether the running binary is reading from the same keyspace the data was written to. Old Spaces written by 3.0.0.7a or earlier live in whatever keyspace the old `cassandra-journal { keyspace = ... }` block named (historically `querki_spaces_prod` in prod); the 1.0.1 binary, with that block ignored, defaults to `akka.messages` and `akka_snapshot.snapshots` and finds nothing for the old persistenceIds.

Some leftover lines in `persistence.conf` that look meaningful are now dead and can be ignored or removed, e.g. `cassandra-journal.meta-in-events-by-tag-view = off` (old namespace, no-op under 1.0.1).

### QL — Querki's embedded language

`querki.ql` implements QL, the user-facing expression language (seen in `[[...]]` blocks in Wikitext). `QLEcot`, `Invocation`, `QLFunction`, and `CodeType` are the core abstractions. Many Ecots contribute QL functions via `InternalMethod` / `SingleContextMethod` — grep for those to understand how new functions get registered. Wikitext parsing lives in `querki.qtext` (shared between client and server).

### Testing layers

Three distinct test styles, all under `scalajvm/test/`:

1. **Unit tests** (`querki/test/QuerkiTests.scala` base class, individual specs like `QLTests`, `TypeTests`, `PropertyTests`). Use stub Ecots (`PublicUrlStub`, `UserAccessStub`, `ControllableTimeProvider`), no real Actors. Fast. Run with `sbt utst`.
2. **Scenario tests** — the owner's preferred term; historically "mid tests" (`querki/test/mid/`). Tagged `@Slow`, so included in `sbt ftst`. `FullMidTests` composes many sub-suites (basic, conversations, security, publication) into one engine boot to save startup time. They hit the real server via the API layer. The test DSL is in `AllFuncs.scala` / `TestOp.scala`.
3. **Functional tests** (`querki/test/functional/`). Browser-driven (Selenium-ish) tests against the old client. Heaviest to run; these will be replaced by the new client's own scenario tests.

There's also `querki/test/regression/`. The old Scala.js client's own tests are not run (they have decayed).

`RealTestingEcot` and `TestingEcot` (`querki.test`) provide test-only hooks that production code must not call.

The owner's testing philosophy — the rationale behind the "mid"/scenario test style, the "nuanced 100%" coverage goal, determinism, and coding-for-testing — is summarized in `querki/planning/reference-philosophy-of-testing.md` (condensed from his "A Philosophy of Testing" blog series). Read it before designing new test infrastructure.

## Conventions and Gotchas

- **Import `querki.globals._` at the top of server files**, not a grab bag. It brings in `Ecology`, `EcologyMember`, `Future`, `Config`, `QLog`, `fut` (alias for `Future.successful`), `OID`, `SpaceState`, `PublicException`, etc. There's a parallel `querki.globals` on the Scala.js side.
- **`awaitHack` means "this is a known bug, fix it"**; `awaitIntentionally` means "verified synchronous, ok to block." Don't sprinkle new `Await.result` calls without using one of those markers.
- `-Xfatal-warnings` + `-Ywarn-unused:imports` are on. Unused imports will break the build. `querkiScalacOptions` in `build.sbt` also carries a long list of `-Wconf:...:s` suppressions — mostly Scala 2.13 collection deprecations left over from the 2.12 → 2.13 upgrade, plus Twirl's spurious unused-import warnings and autowire macro noise. Those are a to-be-fixed-incrementally backlog: prefer fixing new code over adding more suppressions.
- The server-side `Ecology` type is `EcologyBase[SpaceState, EcotImpl]`; the client's is different (lives in `querki.ecology` within `scalajs/`). Shared code uses the abstract `EcologyBase[ST, ET]` form.
- Routes are in `scalajvm/conf/routes`. The main ones: `/u/:user/:space/` → SPA; `/raw/...` → server-rendered HTML; `/_apiRequest` and `/u/:user/:space/_apiRequest` → autowire RPC; `/graphql/:user/:space` → GraphQL.
- `build.sbt` contains a number of `TODO: upgrade when ...` notes that document the dependency chain blocking Play, Akka, Scala, and sbt upgrades. When touching deps, respect those chains.
- The build has `pipelineStages := Seq(digest, gzip)` and uses `sbt-web-scalajs`; the Scala.js stage is forced to `FullOptStage` in the client project because sbt-web-scalajs otherwise only emits fastOpt.
- **Logback additivity.** `conf/logback.xml` deliberately attaches `<appender-ref>` only to `<root>`; named loggers below it set per-package levels and have **no** appender-refs. Adding an `<appender-ref>` to a named logger without `additivity="false"` causes every event to be written twice (once by the named logger, once by root). If you want to add a new per-package level, just add `<logger name="..." level="..."/>` — don't copy an `<appender-ref>` line.
- **Docker tag must match `appV`.** `sbt docker:publishLocal` tags the image as `querkiserver:<appV>`, where `appV` is set near the top of `build.sbt`. Bumping `appV` does not delete the old image tag, so `docker run ... querkiserver:<old-tag>` will silently keep running the old binary while you think you're testing the new code. The mise tasks (`mise run start`, `run`, `push`, `deploy`) default to the current `appV`, which avoids this; only pass a version when you mean an older one.

## Where to Look First

- **New API function (client calls server)**: define the trait in `scala/shared/src/main/scala/querki/<area>/<Area>Functions.scala`, implement it in `scalajvm/app/querki/<area>/<Area>FunctionsImpl.scala`, call it from the client via `autowire` in `scalajs/src/main/scala/querki/`.
- **New QL function**: find an existing Ecot in the relevant domain (e.g. `querki.logic.LogicModule`, `querki.collections.CollectionsModule`) and add a `new InternalMethod(...)` under its `lazy val props`.
- **New Property or Type available to users**: same pattern — add to an Ecot's `props` / `types` / `things` seqs; `CoreEcot.addSystemObjects` merges them into the System Space automatically.
- **Changing persisted events**: add a new message class with a fresh `(ecotId, localId)` in `persistentMessages`, write an evolution, and never delete the old one.
- **The client rewrite**: the Scala.js client in `scalajs/` is slated to be replaced by a new Scala 3 / Calico client, built in parallel as a separate sbt project. Planning, status log and the phased implementation plan are in `planning/newclient/` (start with its `README.md`). Until cutover, avoid behavior changes to the old client.
