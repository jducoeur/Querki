---
name: querki-release
description: Build a Querki release (or SNAPSHOT) and deploy it to the Test environment (Querki-test-env on Elastic Beanstalk). Use when asked to build and upload a new release, push a build to Test, deploy to Test, cut a release, or bump the version. For Prod, use querki-prod instead.
---

# Build, push and deploy Querki to Test

All commands run from `querki/`. Tasks live in `mise-tasks/`; the version's single source of truth is `appV` in
`build.sbt`. There is no `Dockerrun.aws.json` to edit any more: `deploy` generates it.

## Versions

Querki versions are `epoch.major.minor.patch`:
- **epoch**: a business-level change to how Querki works (currently 3). Only on the user's explicit say-so.
- **major**: big new user-facing features.
- **minor**: small user-facing features (the most common).
- **patch**: upgrades and purely internal changes.

Work in progress is `X-SNAPSHOT`. SNAPSHOTs may go to Test as often as needed, never to Prod.

- `mise run bump <epoch|major|minor|patch>` starts a SNAPSHOT from a release (3.0.0.13 → minor → 3.0.1.0-SNAPSHOT).
  From a SNAPSHOT it only retargets (3.0.0.14-SNAPSHOT → minor → 3.0.1.0-SNAPSHOT; already big enough → no change).
- `mise run bump release` drops `-SNAPSHOT`.
- `mise run bump --set <version>` for anything else.

If the user doesn't say which level, propose one from what changed since the last release (`git log` since the last
`Release …` commit) and ask. Don't guess silently.

## Steps

1. `mise run status`: note `appV` and what Test and Prod are running. If Test isn't `Ready`, stop and report.
2. **Version.** Decide with the user:
   - *Test build of work in progress:* make sure `appV` is a SNAPSHOT (bump if it's still the last release).
   - *Real release:* `appV` must be the final number (`bump release`, or `bump <level>` then `bump release`). The
     release number must not already exist in ECR; `push` refuses to overwrite a release tag.
3. **Test:** `mise run utst`, in the background (it takes a while). It prints only a summary and exits non-zero on
   failure; the full log is in `target/test-logs/utst.log`. If it fails, stop and report the failures rather than
   releasing. Run `mise run ftst` too if the user asks, or if the change touches persistence, security or the API
   layer, ask whether they want it. Don't start the build until the tests have passed.
4. **Build:** `mise run image`, in the background.
5. **Smoke-test locally** (recommended, ask whether to skip): follow the querki-local skill's start / check / stop.
   `start` itself fails if the local landing page doesn't report the expected version.
6. **Push:** `mise run push`. This uploads the full image and can take several minutes; run it in the background.
7. **Deploy:** `mise run deploy test`, in the background. It registers the version in the `querki-test` Beanstalk
   app, updates `Querki-test-env`, waits for it, prints any WARN/ERROR events, and fails if the environment isn't
   running the new version afterwards. Then it fetches `https://test.querki.net/` and fails unless the landing
   page's footer reports the new version (`v3.0.1.0-SNAPSHOT`, not the timestamped Beanstalk label).
   SNAPSHOT deployments get a timestamped Beanstalk label (`X-SNAPSHOT-yyyymmdd-hhmmss`). Add `--dry-run` first if
   anything looks unusual.
8. **Check it:** open `https://test.querki.net/` (the Route53 name for Test; don't use the raw
   `*.elasticbeanstalk.com` CNAME) in the built-in browser. Confirm that Querki loads and that the footer shows
   the version you deployed (`mise run check-version test` checks the same thing from the command line). Report
   the final `mise run status`.

## Running commands

Run each step as a single plain `mise run …` command: no pipes, `&&` chains, redirects or `sbt` invoked
directly. Those match the user's allow-list; compound commands trigger permission prompts. If something isn't
covered by a task, say so rather than improvising a shell pipeline. A task is better than a workaround.

## Rules

- Never commit, tag or push to git; the user does that. When a release is done, tell them which files changed
  (normally just `build.sbt`), so they can commit (`Release X` is their usual message).
- Never deploy to Prod from this skill; that's querki-prod.
- Health `Yellow`/`Warning` on Test has been seen before without anything being broken. Report it, but it isn't by
  itself a failure. `Red`, the version not changing, or the landing page reporting the wrong version, is.
- If a step fails, report the output and stop. Don't retry deploys in a loop or start editing the deploy scripts
  unasked.
