---
name: querki-local
description: Build Querki's Docker image and run it on the local machine (localhost:9000) to kick the tires on a change. Use when asked to run Querki locally, try a change in the local Docker, smoke-test a build, or as the first step before a release.
---

# Build and run Querki locally

All commands run from `querki/` (the directory holding `mise.toml`). The tasks live in `mise-tasks/` and read the
version from `appV` in `build.sbt`; never pass a version unless the user asks for a specific one.

## Steps

1. **Check the state:** `mise run status`. That shows `appV`, whether a local Querki container is already running,
   and the test/prod environments.
2. **Local infrastructure:** `mise run start` refuses to run unless the `cassandra-local` and `ministack-local`
   containers are up. If they aren't, run `mise run local-up` (Cassandra can take a minute to become healthy).
   Docker Desktop must be running; if `docker info` fails, ask the user to start it. Don't start it yourself.
3. **Build the image:** `mise run image` (runs `sbt -batch Docker/publishLocal`, producing `querkiserver:<appV>`).
   This takes several minutes, so run it in the background. A compile failure here is a real failure: report it and
   stop; don't work around it.
   - The image is built from the working tree, uncommitted changes included. That's normally what's wanted, but
     mention it if the tree has changes unrelated to the task.
   - If `appV` is a release (no `-SNAPSHOT`) and the user is working on a new change, point out that they probably
     want `mise run bump <level>` first, so the local image doesn't overwrite the released version's tag.
4. **Start it:** `mise run start`. This runs the container detached as `querki-local` and waits (default 300s)
   until `http://localhost:9000/` answers, then checks that the landing page's footer reports the expected
   version (catching a stale image). If it fails, it prints the tail of the log; read `mise run logs -n 500` for
   more before diagnosing.
5. **Kick the tires:** at minimum, confirm the login page loads and its footer shows the version you built. If the change is user-visible, use the built-in
   browser at `http://localhost:9000` to look at the affected page. Logging in needs the user's local admin
   password: ask the user to sign in in the browser pane, never type a password yourself.
   Check `mise run logs --errors` for `ERROR` lines or exceptions after exercising the change.
6. **Stop it** when done, unless the user wants to keep using it: `mise run stop`. Leave `local-up`'s infrastructure
   running; it's cheap and slow to restart.

## Notes

- Run each step as a single plain `mise run …` command (no pipes, `&&` chains or redirects), so it matches the
  user's allow-list. `mise run utst` / `mise run ftst` run the tests that way.

- `mise run run [version]` is the foreground equivalent of `start`, for the user at a terminal. Don't use it
  yourself, because it blocks.
- Only one Querki can hold port 9000. `start` replaces an existing `querki-local` container, but a Querki the user
  started with `mise run run` in a terminal will block it. If port 9000 is taken by something else, ask.
- Don't touch `localsecrets*.conf` or `aws_creds`; `local-up` handles the secrets.
