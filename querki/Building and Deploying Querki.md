Building and deploying is scripted with [mise](https://mise.jdx.dev/) tasks (in `querki/mise-tasks/`, shared helpers in `querki/scripts/release-lib.sh`). Run them from `querki/`; `mr` below is shorthand for `mise run`. The full list, with descriptions, is in `mise tasks`.

The version number lives in **exactly one place**: `appV` in `build.sbt`. Every task reads it from there, so you normally never type a version. (There is no longer a `Dockerrun.aws.json` to keep in sync; `deploy` generates one per deployment.)

### Versions

Querki versions are `epoch.major.minor.patch`. Work in progress is `X-SNAPSHOT`. SNAPSHOTs can go to Test as often as you like, and can never go to Prod.

* `mr bump <epoch|major|minor|patch>`: from a release, start the next SNAPSHOT (`3.0.0.13` → `minor` → `3.0.1.0-SNAPSHOT`). From a SNAPSHOT, it only retargets (`3.0.0.14-SNAPSHOT` → `minor` → `3.0.1.0-SNAPSHOT`).
* `mr bump release`: drop the `-SNAPSHOT`.
* `mr bump --set <version>`: set anything else.
* `mr version`: print the current version.

### Releasing to Test

* `mr bump ...` as appropriate, then `mr utst` (and `mr ftst` if warranted). These print a summary; the full logs are in `target/test-logs/`.
* `mr image`: build `querkiserver:<appV>` into the local Docker (`sbt Docker/publishLocal`).
* Kick the tires locally (see "Running Querki Locally").
* `mr push`: log into ECR, tag and push. It refuses to overwrite a release tag that's already in ECR (use `--force` if you really mean it); SNAPSHOT tags get overwritten freely.
* `mr deploy test`: put a Dockerrun bundle in the Beanstalk S3 bucket, register it as a version in the `querki-test` application, update `Querki-test-env`, wait for it to settle, and report events and health. Finally it checks that https://test.querki.net/ reports the new version in its landing-page footer. SNAPSHOTs get a timestamped version label (`X-SNAPSHOT-yyyymmdd-hhmmss`), since the same SNAPSHOT gets deployed repeatedly.
* Kick the tires on Test, at https://test.querki.net/.

### Releasing to Prod

* `mr promote`: deploy whatever release is on Test to `Querki-prod-env`. Refuses SNAPSHOTs, and asks for confirmation (`--yes` skips that).
* Rollback: `mr deploy prod <older-version>` redeploys an earlier release that's still in ECR.

### Other tasks

* `mr status`: the current `appV`, the local Querki container, and the version and health of Test and Prod.
* `mr check-version <local|test|prod> [version]`: check the version the landing page's footer reports (defaults to expecting `appV`). Versions before 3.0.1.0 don't report one.
* `--dry-run` on `deploy` and `promote` shows what would change in AWS without changing it.
* `mr awslogin`: just log Docker into ECR (`push` does this itself).

With Claude Code, the `querki-local`, `querki-release` and `querki-prod` skills (in `querki/.claude/skills/`) drive the same tasks: "build and deploy a new release to Test", then "promote it to Prod".

### Housekeeping

* **Occasionally**, go into ECR and delete some of the older images, and old application versions in Beanstalk (each SNAPSHOT deployment leaves one).
* **TODO:** in the medium term, this should evolve into a proper CI/CD mechanism.
