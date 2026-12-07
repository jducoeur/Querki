---
name: querki-prod
description: Deploy a Querki release to Production (Querki-prod-env), normally by promoting what's on Test, or roll Prod back to an earlier release. Use only when the user explicitly asks to deploy, promote or roll back Prod.
---

# Deploy Querki to Prod

Prod is querki.net, which real users depend on. This skill always ends in an explicit human yes before anything
changes.

## Promote Test to Prod (the normal case)

1. `mise run status`. Confirm:
   - Test is `Ready`, on a **release** version (no `-SNAPSHOT`), and not `Red`.
   - Prod is `Ready` and on a different version.
   If any of that isn't true, stop and report. `promote` would refuse anyway.
2. Show the user what's going out: the Test version, the version Prod is on now, and the commits between them
   (`git log --oneline <prod-version-commit>..<test-version-commit>`; find them via the `Release X` commit messages
   where they exist). Ask whether the release has been checked on Test.
3. Ask for an explicit go-ahead naming the version: "Deploy 3.0.1.0 to Prod?" Only a clear yes from the user in
   this conversation counts.
4. Dry-run first: `mise run promote --dry-run`.
5. `mise run promote --yes`. (`--yes` skips the script's terminal prompt, which you can't answer; the user's
   chat confirmation replaces it.) Run it in the background; it waits for Beanstalk to finish.
6. Confirm the result. The deploy itself fails unless `https://querki.net/` reports the promoted version in its
   landing-page footer. Then run `mise run status`, open `https://querki.net/` in the built-in browser, and check
   that it loads and that the footer shows the promoted version. Report the outcome plainly, including any
   WARN/ERROR events the deploy printed.

Run each step as a single plain `mise run …` command (no pipes, chains or redirects), so it matches the user's
allow-list.

## Roll back

`mise run deploy prod <older-release> --yes` redeploys an earlier release that's still in ECR (Beanstalk reuses
the existing application version). Same rules: show the current and target versions, get an explicit yes, and
dry-run first.

## Rules

- Never deploy a SNAPSHOT to Prod; the scripts refuse, and don't work around that.
- Never combine a Prod deployment with building or pushing a new image. Prod only gets images that went to Test
  first, so a release goes through querki-release first.
- If the deployment fails, or Prod ends up `Red` or on the wrong version, report it immediately with the events
  output and ask whether to roll back. Don't roll back on your own initiative.
