# AWS RDS MySQL Upgrade (5.7 → 8.0 → 8.4)

The runbook for upgrading Querki's RDS databases. The test environment was done first (November 2026);
production follows the same steps.

**How to use this doc:** Parts A–D are the procedure, in order. Each step says *what to do*; when a step
depends on something non-obvious, it links to a **"Why:"** section further down. Follow the steps top to
bottom and tick the boxes in a copy for the environment you're working on.

Related docs: [`mysql_upgrade_plan.md`](mysql_upgrade_plan.md) (overall strategy, code changes),
[`mysql_smoketests.md`](mysql_smoketests.md) (post-upgrade checklist),
[`local_mysql_upgrade.md`](local_mysql_upgrade.md) (the local rehearsal),
[`charset_migration.md`](charset_migration.md) (deferred `utf8mb4` work).

---

## Status

**Test: done, on 8.4.** Timeline:
- 2026-11-01: pre-upgrade check against 5.7 (0 errors). Built `querki-test-mysql80`. Upgraded to
  `8.0.46-rds.20260908`; the engine reports `8.0.46-eol-2-rds.20260908`. Post-upgrade values confirmed:
  `sql_mode=NO_ENGINE_SUBSTITUTION`, `character_set_server=utf8mb3`, `max_allowed_packet=1073741824`.
- 2026-11-21: converted `querki@%` and `admin@%` to `caching_sha2_password`, restarted the app server, and
  it reconnected fine (this confirmed TLS; see [Why: TLS](#why-tls-and-caching_sha2_password)).
  Pre-upgrade check for 8.4.13: 5 errors, all RDS-managed system variables (see
  [Why: test's 8.0 → 8.4 check results](#test-environment-80--84-check-target-8413)). Built
  `querki-test-mysql84`, took a manual snapshot, upgraded to 8.4, restarted the app server. The app
  works.
- Still to record for test:
  - [x] The exact 8.4 engine version (Configuration tab): **`8.4.13`**, a plain release rather than an
        `-rds` patch build.
  - [x] Output of the post-upgrade `SELECT` (step C8.2) on 8.4, all as expected: `VERSION()` = `8.4.13`,
        `sql_mode` = `NO_ENGINE_SUBSTITUTION`, `character_set_server` = `utf8mb3`, `collation_server` =
        `utf8mb3_bin`, `max_allowed_packet` = `1073741824`.
  - [~] Smoketests on 8.4: a partial run, not every step of the checklist, and everything exercised
        works. Judged enough to move on to prod. If prod hits anything, the untested checklist items
        are the first suspects.
  - [ ] Cleanup (Part D).

**Prod: on 8.4 (2026-11-28); cleanup pending.** Preparation started 2026-11-22.
- [x] B0: deployed Querki **3.0.0.13**, the release test runs.
- [x] B1: pre-upgrade check for 8.0.46: **0 errors**. Thousands of utf8mb3 warnings (expected; prod has
      far more legacy per-Space tables than test), the zero-dates `sql_mode` warning (same as test), and
      check 29 listing **four real accounts** on `mysql_native_password`: `dba@%`, `system_appuser@%`,
      `user_appuser@%` and `querki_dba@%` (plus the reserved `mysql.session` and `mysql.sys`). See
      [Prod's accounts](#prod-environment-accounts).
- [x] B1: `sql_mode` is `NO_ENGINE_SUBSTITUTION`, the same as test, so B4 pins the same value.
- [x] B2 baseline: **10 `system_appuser` + 10 `user_appuser`, all from one client address**, so prod
      runs a single app instance. Expect the same 10 + 10 after each hop.
- [x] B0 VPC: prod's RDS instance is reachable from the existing CloudShell VPC environment (the
      `dba` session shows up in the processlist), so no second environment is needed.
- [~] B3: prod uses `default.mysql5.7-db-…-upgrade`, a group RDS created automatically for prod's
      forced 5.6.51 → 5.7.38 upgrade. It has **no** user-set parameters, so prod has run on MySQL's
      built-in 5.7 defaults ever since: `character_set_server=latin1`,
      `collation_server=latin1_swedish_ci`, `max_allowed_packet=16777216` (`sql_mode` is the same as
      test). The CIO's original **5.6 group** set `utf8`, `utf8_bin`, a 640 MB log file and a 1 GB
      packet, *exactly* test's values. So prod's `latin1` was an accidental regression from that forced
      upgrade. **Decision (2026-11-22): give prod the intended configuration, the same as test**, rather
      than pin the accidental state. B4 and C4 are now identical for both environments. Checked that
      **no prod schemas or tables are `latin1`**, so nothing on disk depends on the accidental server
      default.
- [x] B3 option group: prod uses `default:mysql-5-7-db-…-upgrade`, also auto-created by the forced
      upgrade, not the plain `default:mysql-5-7`. It contains **no options**, so B6 uses
      `default:mysql-8-0`, as on test. B3 is complete.
- [x] B0 decisions:
  - **In-place upgrade**, the path proven on test, not Blue/Green. Querki has few users and none are
    paying, so tens of minutes of downtime per hop is acceptable.
  - **No read replicas.**
  - **Automated backups on, with 30-day retention.**
- [x] B4 (2026-11-27): created the `querki-prod-mysql80` parameter group.
- [x] B5 (2026-11-28): took the manual pre-upgrade snapshot.
- [x] Before B6 (2026-11-28): stopped Querki with Elastic Beanstalk **Actions → Pause environment**,
      which scales the environment to 0 instances. Resume it in place of B8's app-server restart.
- [x] B6–B8 (2026-11-28): upgraded to MySQL 8.0, resumed the environment, and ran the core
      smoketests. They passed. B8 value checks also as expected: `utf8mb3` / `utf8mb3_bin`,
      `max_allowed_packet` 1 GB, 10 + 10 app connections.
- [x] Part C (2026-11-28): upgraded to **MySQL 8.4**.
  - C1: converted `system_appuser`, `user_appuser`, `querki_dba` and `dba` to `caching_sha2_password`.
  - C3: the expected errors, plus check 10's `SET_USER_ID` notice, which is harmless.
  - C4: RDS rejected `utf8mb3` as a `character_set_server` value, so the group uses `utf8`; C4 is
    updated to match.
  - C8 value checks as expected: 8.4, `utf8mb3` / `utf8mb3_bin` (so the `utf8` alias resolved
    correctly), `max_allowed_packet` 1 GB, 10 + 10 app connections.
  - Core smoketests on 8.4 pass.
- [ ] Cleanup (Part D): deliberately waiting a while, to be sure prod is stable on 8.4.

### Quick reference

| | Test | Prod |
|---|---|---|
| RDS endpoint | `ae-test-querki-db.<id>.us-east-1.rds.amazonaws.com` (console) | from the RDS console |
| Alias the app uses | `ae-test-querki-db01` (`test.conf`) | `ae-prod-querki-db01` (`prod.conf`) |
| Schemas | `querkisystem`, `querkiuser` | `querki_system_prod_db`, `querki_user_prod_db` |
| Master user (`$DBA`) | `admin@%` | **`dba@%`** (a historical name) |
| App users | `querki@%`, for both databases | **two**: `system_appuser@%` (`system` DB) and `user_appuser@%` (`user` DB) |
| Other accounts to convert | none | `querki_dba@%` (lower-privilege maintenance account) |
| Original parameter group | `default.mysql5.7` | `default.mysql5.7-db-…-upgrade` (auto-created by RDS; sets nothing) |
| Original option group | `default:mysql-5-7` | `default:mysql-5-7-db-…-upgrade` (auto-created by RDS; no options) |
| 8.0 / 8.4 option group | `default:mysql-8-0` / `default:mysql-8-4` | same as test |
| Server charset in the new groups | `utf8` / `utf8_bin` | `utf8` / `utf8_bin`: **restored** from the accidental live `latin1` / `latin1_swedish_ci` |
| `max_allowed_packet` in the new groups | 1 GB | 1 GB: **restored** from the accidental live 16 MB |
| 8.0 parameter group | `querki-test-mysql80` | `querki-prod-mysql80` |
| 8.4 parameter group | `querki-test-mysql84` | `querki-prod-mysql84` |
| 8.0 engine version | `8.0.46-rds.20260908` | same as test |
| 8.4 engine version | `8.4.13` | same as test |

Endpoint IDs are deliberately left out of this file (it's in git). Copy them from the RDS console.

---

## Part A: Get a shell that can reach the database

The RDS instances are private (no route from a laptop), so every database step runs from **AWS CloudShell
in a VPC environment**. See [Why: reaching the RDS instance](#why-reaching-the-rds-instance) for the
diagnosis and the alternatives.

### A1. One-time setup per VPC (already done for test)

Do this once for each VPC. If prod's RDS instance is in a different VPC from test's, do it again there.

1. **Find the instance's VPC and security group.** RDS console → Databases → the instance →
   **Connectivity & security**: note the **VPC** and the **VPC security groups** entry.
2. **Create a security group for CloudShell.** EC2 console → **Security Groups** → **Create security
   group**:
   - Name `cloudshell-dbcheck`, in that VPC.
   - **No inbound rules.** Leave the default allow-all outbound rule.
3. **Let it into RDS.** In step 1's Connectivity & security tab, click the security group's name. This
   opens it in the EC2 console (the RDS console only *shows* rules). If several groups are listed, use
   the one whose inbound rules already allow 3306. Then:
   - **Inbound rules** tab → **Edit inbound rules** → **Add rule**.
   - **Type:** `MYSQL/Aurora`. This fills in TCP port 3306.
   - **Source:** `Custom`. Click the box beside it, type `cloudshell`, and pick `cloudshell-dbcheck` from
     the dropdown. If it isn't listed, the group is in the wrong VPC.
   - **Description:** `temp: CloudShell upgrade check`.
   - **Save rules.** You'll remove this rule in Part D.
4. **Create the CloudShell VPC environment.** Open CloudShell (the `>_` icon in the console header,
   region us-east-1). Use **Actions** (or the `+` dropdown) → **Create VPC environment**:
   - Name: e.g. `querki-db`.
   - VPC: the instance's VPC.
   - Subnet: a **private subnet that routes out through a NAT gateway**, so the shell can download
     things. See [Why: CloudShell internet access](#cloudshell-vpc-environments-internet-access-and-persistence).
   - Security group: `cloudshell-dbcheck`.

   It opens as a new CloudShell tab. Next time, choose the same environment rather than creating
   another.

### A2. Every session: install MySQL Shell and the CA bundle

A VPC environment **loses its home directory between sessions**, so redo this each time you come back.

```bash
uname -m     # should say x86_64; if it says aarch64, download the ARM tarball instead

# MySQL Shell 9.7.1, the version every check so far has used:
curl -L -o mysql-shell.tar.gz \
  'https://downloads.mysql.com/archives/get/p/43/file/mysql-shell-9.7.1-linux-glibc2.28-x86-64bit.tar.gz'
tar xzf mysql-shell.tar.gz
rm mysql-shell.tar.gz                      # saves ~240 MB of the ~1 GB home directory
export PATH="$PWD/mysql-shell-9.7.1-linux-glibc2.28-x86-64bit/bin:$PATH"
mysqlsh --version                          # should report 9.7.1

# AWS's public RDS certificate bundle (not a secret):
curl -o global-bundle.pem https://truststore.pki.rds.amazonaws.com/global/global-bundle.pem
ls -l global-bundle.pem                    # must exist and be non-empty (a list of certificates)
```

Run everything from your home directory (`cd ~`). The commands below refer to the bundle as
`./global-bundle.pem`, so they only find it from the directory you downloaded it into.

If `tar` says "not in gzip format", you downloaded a web page instead of the file; see
[Why: MySQL Shell download](#why-mysql-shell-download-and-version).

The `export PATH` only lasts for the current shell. If CloudShell reconnects, re-run it, or call the
binary by its path: `./mysql-shell-9.7.1-linux-glibc2.28-x86-64bit/bin/mysqlsh`.

### A3. Set the endpoint and connect

```bash
export RDS=<rds-endpoint>          # full hostname from the RDS console
export DBA=dba                     # the master user: `dba` on prod, `admin` on test
getent hosts $RDS                  # a 10.x address is expected: the instance is private
                                   # (CloudShell has no `dig`; getent is always there)
ls -l global-bundle.pem            # still there? If not, re-run A2's curl

# Interactive SQL session as the master user:
mysqlsh --sql --ssl-mode=VERIFY_IDENTITY --ssl-ca=./global-bundle.pem $DBA@$RDS:3306
```

It prompts for the master password. To leave, type **`\quit`** (or `\q`, or press Ctrl-D). The classic
client's `quit;` doesn't work here. MySQL Shell's own commands always begin with a backslash, so in
`--sql` mode `quit;` is sent to the server as SQL and fails as a syntax error.

If it fails:
- **`MySQL Error 2003 … (60)` or a hang:** a network problem. Check the A1 security group rule and the
  environment's VPC/subnet. See [Why: reaching the RDS instance](#why-reaching-the-rds-instance).
- **`1045 Access denied`:** wrong password.
- **`MySQL Error 2026 (HY000): SSL connection error: SSL_CTX_set_default_verify_paths failed`:**
  `global-bundle.pem` isn't where `--ssl-ca` points. Either it was never downloaded this session (the
  home directory doesn't persist), or you're in a different directory. Run `cd ~`, re-run A2's `curl`,
  and check it with `ls -l`. The error mentions neither the file nor its path, which is what makes it
  confusing.
- **Any other `2026` or certificate error:** check the bundle as above. As a last resort,
  `--ssl-mode=REQUIRED` still encrypts the connection but skips the certificate check.

Use `mysqlsh` rather than CloudShell's built-in `mysql` command. See
[Why: mysqlsh vs. the built-in mysql](#why-mysqlsh-vs-the-built-in-mysql-client).

---

## Part B: Hop 1, 5.7 → 8.0

### B0. Before starting (prod only; already true for test)

- [ ] The environment runs a release with **Connector/J 8.0.33** and the driver-compatibility fixes (the
      `LocalDateTime` converter and the `SQLSyntaxErrorException` catch). Test was on this before its
      upgrade; deploy the same release to prod first and let it run against 5.7 for a while. See
      [Why: prerequisites](#why-prerequisites).
- [ ] **Decide: in-place upgrade or Blue/Green.** Test was upgraded in place (Modify), with tens of
      minutes of downtime per hop. The steps below are the in-place path, proven on test. Blue/Green
      gives much shorter downtime and an easier rollback, but hasn't been tried here. See
      [Why: downtime, Blue/Green and rollback](#why-downtime-bluegreen-and-rollback).
- [ ] Check for **read replicas** (RDS → Databases: replicas are listed nested under the primary).
      Test has none. If prod has any, read the replicas note under
      [Why: downtime, Blue/Green and rollback](#why-downtime-bluegreen-and-rollback) first.
- [ ] Check that **automated backups** are on: Maintenance & backups tab → backup retention period
      above 0.
- [ ] Plan for **8.0 → 8.4 soon after**, in a separate maintenance window. 8.0 is past end-of-life and
      probably carries an Extended Support surcharge; see [Why: rollout order](#why-rollout-order).
- [ ] Announce the downtime if needed. The app is unusable from the start of the Modify until it
      reconnects afterwards.

### B1. Pre-upgrade check (target 8.0.46)

From CloudShell, after A2 and A3:

```bash
mysqlsh --ssl-mode=VERIFY_IDENTITY --ssl-ca=./global-bundle.pem \
  -- util check-for-server-upgrade $DBA@$RDS:3306 --target-version=8.0.46
```

**Go ahead only if it reports `Errors: 0`.** Test and prod both did, with 73 and thousands of warnings
respectively. Expected warnings:
- **utf8mb3**: a long list of tables on test, thousands on prod. Expected, deferred to the charset
  project.
- **Authentication plugin** (checks 20, 29, 31): lists the accounts on `mysql_native_password`. **Write
  down every one that isn't `mysql.session` or `mysql.sys`**; you'll convert them all in C1. Test had
  `admin@%` and `querki@%`. Prod has `dba@%`, `system_appuser@%`, `user_appuser@%` and `querki_dba@%`.
- **Zero dates** (check 16): the `sql_mode` setting is flagged, not the data. Expected; see
  [Why: sql_mode](#sql_mode).

Anything not in that list needs a look before going further. See
[Why: test's 5.7 check results](#test-environment-57--80-check).

Also capture the current `sql_mode` for B4:

```sql
SELECT @@global.sql_mode;      -- test: NO_ENGINE_SUBSTITUTION
```

### B2. Check the app's connections (baseline)

Write down how many connections the app holds now, so you can confirm they all come back after the
upgrade:

```sql
SELECT user, SUBSTRING_INDEX(host, ':', 1) AS client, COUNT(*)
  FROM information_schema.processlist
 GROUP BY user, client;
```

(`host` includes each connection's port, so grouping by `host` alone gives one row per connection.
`SUBSTRING_INDEX` strips the port. The rows for your own `$DBA` session and for RDS's internal `rdsadmin`
connections are normal and don't need checking.)

On test that's about 20 `querki` connections from one host: 10 per database × 2 databases × 1 app
instance. Prod uses a separate account per database, so expect about **10 `system_appuser` and 10
`user_appuser` connections per app instance**. Note both counts; after each hop, **both** accounts
must come back. See [Why: the app's connection pool](#why-the-apps-connection-pool).

### B3. Find the current parameter and option groups

RDS console → the instance → **Configuration** tab: note the **DB instance parameter group** and
**Option group**. Then list the parameters that differ from the engine defaults (the AWS CLI is
preinstalled in CloudShell):

```bash
aws rds describe-db-parameters --db-parameter-group-name <current-parameter-group> --source user \
  --query 'Parameters[].[ParameterName,ParameterValue]' --output table
```

Test (on `default.mysql5.7`) gave:

| Parameter | Value |
|---|---|
| `character_set_server` | `utf8` |
| `collation_server` | `utf8_bin` |
| `innodb_log_file_size` | `671088640` |
| `max_allowed_packet` | `1073741824` |

Prod (on an RDS auto-created `default.mysql5.7-db-…-upgrade` group) gave **nothing**.

**Don't rely on that listing alone. Also ask the live server what it's actually running with:**

```sql
SELECT @@global.sql_mode, @@character_set_server, @@collation_server,
       @@max_allowed_packet, @@innodb_log_file_size;
```

| | Test | Prod |
|---|---|---|
| `sql_mode` | `NO_ENGINE_SUBSTITUTION` | `NO_ENGINE_SUBSTITUTION` |
| `character_set_server` | `utf8` | **`latin1`** |
| `collation_server` | `utf8_bin` | **`latin1_swedish_ci`** |
| `max_allowed_packet` | `1073741824` (1 GB) | **`16777216` (16 MB)** |
| `innodb_log_file_size` | `671088640` | `134217728` |

The two environments differ because prod's auto-created group sets nothing, so prod runs on MySQL's
built-in 5.7 defaults. **If the live values differ from what was intended, find out why before
pinning them.** On prod, the earlier custom group from before the forced upgrade showed the intended
values (test's), so B4 restores those instead of pinning the accident:

```bash
aws rds describe-db-parameters --db-parameter-group-name <the older custom group> --source user \
  --query 'Parameters[].[ParameterName,ParameterValue]' --output table
```

[Why: parameter groups](#why-parameter-groups) explains each choice, and which 5.7 parameters were
removed or renamed in 8.0.

**Check the option group's contents, not just its name.** It may be plain `default:mysql-5-7` (test) or
an auto-created `default:mysql-5-7-db-…-upgrade` (prod). Either way, what matters is whether it contains
any options:

```bash
aws rds describe-option-groups --option-group-name <current-option-group> \
  --query 'OptionGroupsList[].Options[].[OptionName,OptionVersion]' --output table
```

- **No options:** nothing to carry over. Use `default:mysql-8-0` in B6.
- **Any options:** create a matching 8.0 option group (**Option groups** → **Create group**, engine
  `mysql`, major version `8.0`) with the same options, and check that each one is available for 8.0.

### B4. Build the 8.0 parameter group

1. RDS console → **Parameter groups** → **Create parameter group**:
   - **Engine type:** MySQL Community
   - **Parameter group family:** `mysql8.0`
   - **Type:** DB Parameter Group (*not* a cluster parameter group, which is for Aurora)
   - **Name:** `querki-prod-mysql80` (test: `querki-test-mysql80`)
   - **Description:** e.g. `Querki prod, MySQL 8.0, sql_mode and charset pinned`
   - **Create**.
2. Select it → **Edit**, find each parameter below, set the value, then **Save changes**:

   **The same values for both environments:**

   | Parameter | Value | Notes |
   |---|---|---|
   | `sql_mode` | `NO_ENGINE_SUBSTITUTION` | The live value in both. |
   | `character_set_server` | `utf8` | Live on test. **Restored on prod**, whose live value is the accidental `latin1`. |
   | `collation_server` | `utf8_bin` | As above (prod's live value is `latin1_swedish_ci`). |
   | `max_allowed_packet` | `1073741824` | Live on test. **Restored on prod** (live: 16 MB). |

   These are the intended configuration (the CIO's original 5.6 group), and the exact values test
   validated on 8.0 and 8.4. See [Why: parameter groups](#why-parameter-groups).

   **Don't** carry `innodb_log_file_size` over. Leave `default_authentication_plugin` at its default.
   See [Why: parameter groups](#why-parameter-groups).
3. Verify:
   ```bash
   aws rds describe-db-parameters --db-parameter-group-name querki-prod-mysql80 --source user \
     --query 'Parameters[].[ParameterName,ParameterValue]' --output table
   aws rds describe-db-parameters --db-parameter-group-name querki-prod-mysql80 \
     --query "Parameters[?ParameterName=='sql_mode'].[ParameterName,ParameterValue,Source]" --output table
   ```
   The first should list `character_set_server`, `collation_server` and `max_allowed_packet`.
   **`sql_mode` won't be in that list** if your value matches RDS's own default. That's why the second
   query checks it directly: expect `NO_ENGINE_SUBSTITUTION | system`. See [Why: sql_mode](#sql_mode).

   If the console's `sql_mode` editor won't take the value, set it from the CLI:
   ```bash
   aws rds modify-db-parameter-group --db-parameter-group-name querki-prod-mysql80 \
     --parameters "ParameterName=sql_mode,ParameterValue=NO_ENGINE_SUBSTITUTION,ApplyMethod=immediate"
   ```
4. **Don't attach the group yet.** An 8.0 group can't be attached to a 5.7 instance. You attach it in B6.

### B5. Manual snapshot

Do this **immediately before** the Modify, so the snapshot has the latest data.

RDS console → the instance → **Actions** → **Take snapshot** → name it e.g.
`querki-prod-pre-80-<date>`. **Wait until its status is `available`** (Snapshots → Manual) before going
on.

### B6. Modify the instance

RDS console → the instance → **Modify**. Set these fields and leave everything else alone:

| Field | Set to |
|---|---|
| **DB engine version** | `8.0.46-rds.20260908`, the build test used. Prefer the `-rds` patch build over plain `8.0.46`; see [Why: engine version naming](#why-engine-version-naming-and-auto-minor-upgrade). |
| **Credentials management** | **Self managed**, with the master password field **left blank** (keeps the current password). See [Why: credentials management](#why-credentials-management). |
| **DB parameter group** | `querki-prod-mysql80` |
| **Option group** | `default:mysql-8-0` (or your custom 8.0 option group from B3) |
| **Auto minor version upgrade** | Turn **off** until both hops are done in both environments, so test and prod don't drift apart. See [Why: engine version naming](#why-engine-version-naming-and-auto-minor-upgrade). |

**Continue**, then on the summary page choose **Apply immediately** → **Modify DB instance**.

### B7. Wait for it to finish

The status moves through **Upgrading** (and possibly **Rebooting** or **Modifying**) to **Available**.
On test this took tens of minutes. Don't change anything else on the instance meanwhile. The app
shows database errors throughout.

Follow progress in **Logs & events** → **Recent events**. If RDS's own pre-check rejects the upgrade, it
cancels, leaves the instance **unchanged on 5.7**, and explains why in `PrePatchCompatibility.log` (listed
under Logs). See [Why: what happens during the upgrade](#why-what-happens-during-the-upgrade).

### B8. Post-upgrade checks

1. **Configuration tab:** the engine version is the 8.0 build you picked, and the parameter group shows
   **in-sync**. If it shows **pending-reboot**, use Actions → **Reboot** once.
2. **Server values** (run A2 and A3 again if your CloudShell session expired):
   ```sql
   SELECT VERSION(), @@global.sql_mode, @@character_set_server, @@collation_server, @@max_allowed_packet;
   ```
   Expect a version like `8.0.46-eol-2-rds.20260908`, `NO_ENGINE_SUBSTITUTION`, `utf8mb3`,
   `utf8mb3_bin` and `1073741824`, in both environments. 8.0 reports `utf8` under its explicit name
   `utf8mb3`. On prod this is a deliberate change from its pre-upgrade `latin1` and 16 MB; see B4.

   **If the charset shows `utf8mb4` (8.0's built-in default) or, on prod, still `latin1`, the group's
   values didn't take**, which most likely means the parameter group isn't attached or is pending a
   reboot. If the version contains `eol`, see
   [Why: rollout order](#why-rollout-order).
3. **The app:** Elastic Beanstalk console → the environment → **Actions** → **Restart app server(s)**.
   Then load a Space, and re-run the B2 query: the same number of `querki` connections should be back.
4. **Smoketests:** go through [`mysql_smoketests.md`](mysql_smoketests.md). Watch the dashboard /
   "my Spaces" list (the multi-join queries) and timestamps in particular.
5. Record the version and results in **Status** at the top of this doc.

---

## Part C: Hop 2, 8.0 → 8.4

Start this once 8.0 has validated. Don't leave it for long; see [Why: rollout order](#why-rollout-order).

### C1. Convert the accounts to `caching_sha2_password`

This has to happen **while still on 8.0**. In 8.4, `mysql_native_password` is disabled by default, and
accounts still using it can't log in.

1. Connect as in A3 and list the accounts:
   ```sql
   SELECT user, host, plugin, account_locked FROM mysql.user ORDER BY user;
   ```
2. **Gather each account's current password first.** `ALTER USER … IDENTIFIED WITH
   caching_sha2_password` has to be given one: MySQL can't convert an existing `mysql_native_password`
   hash. Using the *existing* password means nothing else has to change. The app accounts' passwords
   are in the app's AWS Secrets Manager entry. For an account whose password nobody knows, see
   [Prod's accounts](#prod-environment-accounts).
3. Convert every account you wrote down in B1.

   **Prod:**
   ```sql
   ALTER USER 'system_appuser'@'%' IDENTIFIED WITH caching_sha2_password BY '<existing password>';
   ALTER USER 'user_appuser'@'%'   IDENTIFIED WITH caching_sha2_password BY '<existing password>';
   ALTER USER 'querki_dba'@'%'     IDENTIFIED WITH caching_sha2_password BY '<existing or new password>';
   ALTER USER 'dba'@'%'            IDENTIFIED WITH caching_sha2_password BY '<existing master password>';
   ```
   **Test (done):**
   ```sql
   ALTER USER 'querki'@'%' IDENTIFIED WITH caching_sha2_password BY '<existing app password>';
   ALTER USER 'admin'@'%'  IDENTIFIED WITH caching_sha2_password BY '<existing master password>';
   ```
   Do the master account (`dba` / `admin`) **last**, so that if you mistype its password you've already
   finished the others in this session.
4. Re-run step 1's query. None of those accounts should still show `mysql_native_password`. **Leave
   these alone:** `mysql.sys`, `mysql.session`, `mysql.infoschema`, `rdsadmin`, `rds_superuser_role`, and
   any other AWS-internal or reserved account. See [Why: authentication](#why-authentication).

### C2. Restart the app and confirm it reconnects

Elastic Beanstalk → **Actions** → **Restart app server(s)**. Then load a Space and re-run the B2 query.

**You need the restart for this to prove anything.** Connections already open authenticated before the
change and keep working; only new logins test the new plugin. If the app reconnects, TLS is working
and no config change is needed. On test it reconnected fine.

**On prod, check that both app accounts came back:** about 10 `system_appuser` and 10 `user_appuser`
connections per app instance, as in B2. If only one is back, the other account's conversion went
wrong, probably a wrong password. Every query against that database fails while queries against the
other keep working, so the app looks *half* broken.

If it fails with a public-key or handshake error, add `sslMode=REQUIRED` to the `db.system.url` and
`db.user.url` in the environment's conf file. That needs a release. See
[Why: TLS](#why-tls-and-caching_sha2_password).

### C3. Pre-upgrade check (target 8.4)

Use the 8.4 version RDS offers, without the `-rds…` suffix. Test used 8.4.13.

```bash
mysqlsh --ssl-mode=VERIFY_IDENTITY --ssl-ca=./global-bundle.pem \
  -- util check-for-server-upgrade $DBA@$RDS:3306 --target-version=8.4.13
```

**Unlike B1, this check reports errors, and they're expected.** On test it gave **5 errors**, 30
warnings and 3 notices. Every error was a system variable that RDS itself sets:
- `default_authentication_plugin` (counted twice: once in check 1, once in check 7)
- `master_info_repository`
- `relay_log_info_file`
- `relay_log_info_repository`

They don't block the upgrade: the 8.4 server starts from the `mysql8.4` parameter group, which doesn't
contain them. **You confirm that in C4.3.** See
[Why: test's 8.0 → 8.4 check results](#test-environment-80--84-check-target-8413).

Also check:
- **Check 5 (auth methods)** should list **only** `mysql.sys@localhost` and `rds_superuser_role@%`. If the
  master or app account still appears, C1 didn't take.
- **Check 10 (invalidPrivileges)** is a *notice* that the master account, `rds_superuser_role` and
  `rdsadmin` hold `SET_USER_ID`, which 8.4 removes. It's expected and harmless; see the test results.
- **Any error not in the list above** needs a look before going further.

### C4. Build the 8.4 parameter group

1. **Parameter groups** → **Create parameter group**:
   - **Engine type:** MySQL Community
   - **Family:** `mysql8.4`
   - **Type:** DB Parameter Group
   - **Name:** `querki-prod-mysql84` (test: `querki-test-mysql84`)
2. **Edit**, set these values, then **Save changes**:

   The same values as the 8.0 group, and the same for both environments:

   | Parameter | Value |
   |---|---|
   | `sql_mode` | `NO_ENGINE_SUBSTITUTION` |
   | `character_set_server` | `utf8` |
   | `collation_server` | `utf8_bin` |
   | `max_allowed_packet` | `1073741824` |

   Enter `utf8`, not `utf8mb3`. The `mysql8.4` family's allowed-values list for
   `character_set_server` rejects `utf8mb3` (found on prod, 2026-11-28). `utf8` is MySQL's alias for
   `utf8mb3`, so the server still reports `utf8mb3` / `utf8mb3_bin`, which is what C8 checks for.

   8.4 has no `default_authentication_plugin` parameter; its replacement is `authentication_policy`.
   Leave that at its default.
3. Verify, including that none of C3's removed variables are in the group:
   ```bash
   aws rds describe-db-parameters --db-parameter-group-name querki-prod-mysql84 --source user \
     --query 'Parameters[].[ParameterName,ParameterValue]' --output table
   aws rds describe-db-parameters --db-parameter-group-name querki-prod-mysql84 \
     --query "Parameters[?ParameterName=='sql_mode'].[ParameterName,ParameterValue,Source]" --output table
   aws rds describe-db-parameters --db-parameter-group-name querki-prod-mysql84 \
     --query "Parameters[?contains(['default_authentication_plugin','master_info_repository','relay_log_info_file','relay_log_info_repository','authentication_policy'], ParameterName)].[ParameterName,ParameterValue,Source]" \
     --output table
   ```
   - The first query lists the values you set.
   - The second shows `sql_mode`, which may not be in the first list (see B4.3).
   - The third should return **only an `authentication_policy` row**. If any of the other four names
     appears, stop and investigate.

### C5. Manual snapshot

As in B5: name it e.g. `querki-prod-pre-84-<date>`, and wait for `available`.

### C6. Modify the instance

As in B6, with these values:

| Field | Set to |
|---|---|
| **DB engine version** | `8.4.13`, what test runs. If a newer `-rds` build of 8.4.13 is offered by then, that's fine too (see [Why: engine version naming](#why-engine-version-naming-and-auto-minor-upgrade)); don't change the base version. |
| **Credentials management** | **Self managed**, password field blank |
| **DB parameter group** | `querki-prod-mysql84` |
| **Option group** | `default:mysql-8-4` (or a custom 8.4 one) |
| **Auto minor version upgrade** | Still off |

**Apply immediately** → **Modify DB instance**.

### C7. Wait for it to finish

As in B7. A failed RDS pre-check leaves the instance on 8.0, with the reason in
`PrePatchCompatibility.log`.

### C8. Post-upgrade checks

1. **Configuration tab:** the 8.4 engine version, and the parameter group shows **in-sync**.
2. **Server values:**
   ```sql
   SELECT VERSION(), @@global.sql_mode, @@character_set_server, @@collation_server, @@max_allowed_packet;
   ```
   Expect `8.4.13` (no `eol` or `-rds` suffix: it's a plain, supported release), `NO_ENGINE_SUBSTITUTION`,
   `utf8mb3`, `utf8mb3_bin` and `1073741824`, in both environments. This was test's actual result.
3. **The app:** restart the app server, load a Space, re-run the B2 connection count. This is where an
   account you missed in C1 would fail, loudly and straight away.
4. **Smoketests** again, in full.
5. Record the exact engine version and results in **Status**.

---

## Part D: Cleanup (after both hops validate)

- [ ] Remove the temporary **`cloudshell-dbcheck` inbound rule** from the RDS security group (the reverse
      of A1.3).
- [ ] **Do this last, after prod:** delete the CloudShell VPC environment and the `cloudshell-dbcheck`
      group. Until then, keep them for prod, unless prod is in a different VPC and needs its own.
- [ ] Once you're confident you won't roll back, delete the **manual snapshots** (they cost storage) and
      the now-unused **8.0 parameter group**.
- [ ] Decide whether to turn **auto minor version upgrade** back on.
- [ ] Follow-ups that aren't part of this upgrade:
  - **Strict `sql_mode`.** See [Why: sql_mode](#sql_mode).
  - **Explicit `sslMode=REQUIRED`.** See [Why: TLS](#why-tls-and-caching_sha2_password).
  - **Managed master-password rotation.** See [Why: credentials management](#why-credentials-management).
  - **The `utf8mb4` migration.** See [`charset_migration.md`](charset_migration.md).

---
---

# Reference: why each step is the way it is

## Why: rollout order

The upgrade goes **local → test → prod**: local is the rehearsal and surfaces the real issues, test
shakes out the RDS-specific mechanics on data that doesn't matter, and prod comes last. Don't start the
next environment until the previous one has validated and run for a while.

Within each environment the upgrade is **stepped: 5.7 → 8.0, validate, then 8.0 → 8.4**. MySQL only
supports in-place upgrades between consecutive major versions, so RDS only offers 8.0 as the next
version from 5.7. Don't do both hops in one maintenance window.

**Don't linger on 8.0.** The upgraded test instance reported `VERSION()` = `8.0.46-eol-2-rds.20260908`.
The `eol` marks a post-end-of-life build: MySQL 8.0's community support ended in April 2026 and, as far
as we know, RDS standard support for 8.0 has ended too. So 8.0 is probably in RDS **Extended Support**,
as 5.7 was (the 5.7 check's banner said "MySQL 5.7 is now under RDS Extended Support"), and Extended
Support carries a per-vCPU-hour surcharge. Confirm that in the RDS console. Treat 8.0 as a brief
waypoint: do the 8.0 → 8.4 hop soon after 5.7 → 8.0 validates, and for prod schedule the two hops close
together, in separate windows rather than months apart.

## Why: prerequisites

The code must already carry the **Connector/J 8.0.33** driver and the driver-compatibility fixes (the
`LocalDateTime` converter and the `SQLSyntaxErrorException` catch), and that release should already have
run against 5.7 in that environment. The driver bump is the risky part: it changed how values come back
from the database regardless of server version. See the plan doc.

The pre-upgrade check has to be run **per environment**, against that environment's data, even though
we ran it locally first (results in `local_mysql_upgrade.md`). Test and prod data differ from each other
and from a laptop's.

Pending, not a blocker: the conf files' driver class name changes from `com.mysql.jdbc.Driver` to
`com.mysql.cj.jdbc.Driver`. The old name still works as a deprecated alias, and the change ships with
the next release (see the plan doc's action items).

## Why: reaching the RDS instance

The RDS endpoints are **not publicly accessible**: the hostname resolves to a private `10.x` address
inside the VPC (`dig +short <rds-endpoint>` on a laptop, or `getent hosts <rds-endpoint>` in CloudShell,
shows it), so a laptop has no route to it. Connecting from
a laptop fails within seconds:

```
ERROR: MySQL Error 2003 (HY000): Can't connect to MySQL server on '<rds-endpoint>:3306' (60)
```

Error 2003 means no TCP connection was ever made, and `(60)` is macOS's `ETIMEDOUT`. So it's a network
problem, not credentials (that would be 1045) or TLS (2026). It fails after a few seconds rather than
hanging because MySQL Shell's connect timeout is about 10 seconds. **Don't make the instance public**
just to run checks. The ways in, roughly in order of preference:

1. **SSM port forwarding** through any EC2 host in the VPC that runs the SSM agent. Nothing gets opened
   up:
   ```bash
   aws ssm start-session --target <instance-id> \
     --document-name AWS-StartPortForwardingSessionToRemoteHost \
     --parameters host=<rds-endpoint>,portNumber=3306,localPortNumber=3306
   ```
   Then, in another terminal, point `mysqlsh` at `127.0.0.1:3306` with **`--ssl-mode=VERIFY_CA`**
   instead of `VERIFY_IDENTITY`. The certificate is issued for the RDS hostname, not `127.0.0.1`, so the
   hostname check would fail even though the connection is fine. `VERIFY_CA` still validates the
   certificate against `global-bundle.pem`.
   - **The Elastic Beanstalk app instances can serve as the host**, even though they aren't dedicated
     nodes: a tunnel doesn't touch the instance. It works if their instance profile includes the
     `AmazonSSMManagedInstanceCore` policy. To check, see whether the instance appears in **Systems
     Manager → Fleet Manager**. Untried here, but it could be quicker than CloudShell, and the EB
     instances are presumably already allowed into the RDS security group.
2. **AWS CloudShell in a VPC environment**, which is what test used (Part A). Our old bastion host no
   longer connects, and the app runs on Elastic Beanstalk with no dedicated node.
3. **SSH or SSM into a host in the VPC** and run `mysqlsh` there directly.

Whichever you use, the RDS security group must allow inbound 3306 from it.

### CloudShell VPC environments: internet access and persistence

CloudShell is a browser shell in the AWS console, already logged in with your console credentials. By
default it runs on AWS's network. A **VPC environment** launches it inside a VPC and subnet you choose,
which is what lets it reach private resources. Creating one needs IAM permission to create CloudShell
environments and network interfaces in the VPC; an admin user has that.

- **Internet access:** a VPC environment gets no public IP. It reaches the internet only if its
  **subnet routes out through a NAT gateway**, and you need the internet to download MySQL Shell and
  `global-bundle.pem`. If the Elastic Beanstalk instances sit in private subnets, use one of those:
  they must reach the internet somehow, probably through a NAT. In a **public** subnet (routing straight
  to an internet gateway), CloudShell has **no** outbound internet. The fallback is to download the
  files on a laptop and use **Actions → Upload file**, which goes through the console rather than the
  VPC. That's believed to work in VPC environments, but untested here. Test's subnet did have internet
  access.
- **Persistence:** VPC environments **don't keep their home directory** between sessions. That's why A2
  runs every session: the unpacked MySQL Shell and `global-bundle.pem` disappear. The home directory
  holds about 1 GB.
- **Editing security group rules:** the RDS console only *displays* rules. Click the group's name to
  edit it in the EC2 console (A1.3).

## Why: MySQL Shell download and version

- **Use the direct `/get/` or `/archives/get/` URLs, with `curl -L`.** The
  `dev.mysql.com/downloads/file/?id=…` links are the "Begin Your Download" web page (with the Oracle
  login prompt), so `curl` saves HTML under a `.tar.gz` name and `tar` fails with
  `gzip: stdin: not in gzip format`. `head -c 200 <file>` shows the HTML. `-L` makes `curl` follow
  MySQL's redirects.
- **Version 9.7.1** produced the local results and both test checks, and it ran fine against both 5.7
  and 8.0 sources. The current release on the download page (as of November 2026) is **26.10.0**: MySQL
  has moved MySQL Shell to year-based version numbers. Its direct URL is
  `https://dev.mysql.com/get/Downloads/MySQL-Shell/mysql-shell-26.10.0-linux-glibc2.28-x86-64bit.tar.gz`.
  It should work, but newer releases sometimes drop support for older source versions, so stick with
  9.7.1 for like-for-like results.
- **Architecture:** `uname -m` in CloudShell said `x86_64`, hence the `x86-64bit` tarball.

## Why: mysqlsh vs. the built-in mysql client

For plain `SELECT`s, CloudShell's built-in `mysql` command works too, but:
- It's often **MariaDB's** client, which doesn't recognise `--ssl-mode`. Check with `mysql --version`. A
  MariaDB client needs:
  ```bash
  mysql -h $RDS -u $DBA -p --ssl-ca=./global-bundle.pem --ssl-verify-server-cert
  ```
  A MySQL client takes the console's form:
  ```bash
  mysql -h $RDS -u $DBA -p --ssl-mode=VERIFY_IDENTITY --ssl-ca=./global-bundle.pem
  ```
- Once the master account is on `caching_sha2_password` (after C1), an older MariaDB client may no
  longer authenticate.

So use `mysqlsh --sql` for everything (A3). You need `mysqlsh` for the upgrade checks anyway.

## Why: pre-upgrade check results

### Test environment, 5.7 → 8.0 check

Server `5.7.44-rds.20250508`, target 8.0.46. **0 errors, 73 warnings.** Compared with the local run:
- **utf8mb3 (check 4):** same story, different table list. Deferred to `charset_migration.md`.
- **Auth plugin (checks 20, 29, 31):** the accounts on `mysql_native_password` were `admin@%` (master),
  **`querki@%` (the app account)**, and the locked reserved accounts `mysql.session` and `mysql.sys`.
- **Obsolete `NO_AUTO_CREATE_USER` (check 9):** *not* present on RDS, unlike local. Nothing to strip.
- **Zero dates (check 16), new compared with local:** the **setting** is flagged, not the data. No zero
  values were found, but `global.sql_mode` lacks `NO_ZERO_DATE`/`NO_ZERO_IN_DATE`. Not a blocker; see
  [sql_mode](#sql_mode).

### Test environment, 8.0 → 8.4 check (target 8.4.13)

Server `8.0.46-eol-2-rds.20260908`. **5 errors, 30 warnings, 3 notices.** The upgrade went through
anyway, as expected:

- **The 5 errors** are four system variables, with `default_authentication_plugin` counted twice:
  - `default_authentication_plugin = mysql_native_password`, flagged in check 1 (sysVars) and check 7
    (deprecatedDefaultAuth). Removed in 8.4; replaced by `authentication_policy`.
  - `master_info_repository`, `relay_log_info_file` and `relay_log_info_repository`: replication
    bookkeeping, removed in 8.3.

  The app touches none of these; **RDS sets them** in its own 8.0 configuration. The checker reads the
  running 8.0 server's values and complains that 8.4 won't have them. On RDS, though, the 8.4 server
  starts from the `mysql8.4` parameter group, which doesn't contain them, and the community checker
  can't see that. RDS's own pre-upgrade validation knows its configuration and is the real check. If it
  had objected, it would have cancelled and left the instance on 8.0. (Changing
  `default_authentication_plugin` in the 8.0 group would silence one of the errors, but it's a static
  parameter needing a reboot, it leaves the three replication errors, and isn't worth doing.)
- **Check 5 (auth methods):** only `mysql.sys@localhost` and `rds_superuser_role@%`. `querki` and
  `admin` were gone, confirming the C1 conversion. `rds_superuser_role` is an RDS-managed *role*, and
  roles are locked accounts that can't log in. `mysql.session` had dropped off, presumably converted by
  RDS during the 8.0 upgrade.
- **Check 10 (notices):** `admin`, `rds_superuser_role` and `rdsadmin` hold the `SET_USER_ID` privilege,
  which 8.4 removes. It only matters for creating views or stored routines owned by a different user.
  Querki has no views or routines (check 3 found nothing to check), so ignore it.
- **Warnings:** changed defaults (mostly InnoDB tuning and group replication, which Querki doesn't use)
  and deprecated variables (mostly replication settings RDS manages, plus `innodb_log_file_size` and
  `explicit_defaults_for_timestamp`). RDS sets its own values per instance class, and at Querki's size
  none of the performance-related changes should be noticeable.

### Prod environment, 5.7 → 8.0 check

**0 errors.** The warnings are the same kinds as test's, with these differences:
- **utf8mb3:** thousands of entries (e.g. `querki_user_prod_db.uv9v5kfrx.propValue`), against test's
  dozens. Prod simply has many more Spaces with legacy per-Space `s…`/`c…`/`uv…` tables. That makes no
  difference to the upgrade, but makes the deferred `utf8mb4` migration a much bigger job on prod.
- **Zero dates (check 16):** the same `sql_mode` setting warning as test.
- **Checks 29 and 31:** see the next section.

### Prod environment accounts

Prod was set up with more discipline than test, so it has a separate account per role, all on
`mysql_native_password`:

| Account | Role | In C1 |
|---|---|---|
| `dba@%` | RDS master user (a historical name; test's is `admin`) | convert, last |
| `system_appuser@%` | the app, `system` database (`db.system`) | **convert: critical** |
| `user_appuser@%` | the app, `user` database (`db.user`) | **convert: critical** |
| `querki_dba@%` | lower-privilege admin account for routine maintenance, meant for the architect's own use. Probably unused for years. | convert, **with its existing password (known)** |
| `mysql.session@localhost`, `mysql.sys@localhost` | reserved, locked | leave alone |

- **The two app accounts are the ones that matter.** If either is missed or given the wrong password,
  that database's whole connection pool fails after 8.4. Queries against the other database keep
  working, so the app looks *half* broken, which is confusing to diagnose mid-upgrade. That's why C2
  and C8.3 check that both accounts' connections come back.
- **Decided for prod:** the password is known, and nothing is thought to use the account, so it gets
  converted with its existing password. The original idea was that the CIO would mainly use `dba` and
  the architect `querki_dba`; since the CIO stepped back, maintenance has used `dba`. Going back to
  `querki_dba` for routine read-only work is worth considering *after* the upgrade. Keep `dba` for the
  upgrade checker and the `ALTER USER`s, which need broad privileges. Check what `querki_dba` can do
  with `SHOW GRANTS FOR 'querki_dba'@'%';`.
- **In general, if an account's password is unknown:** converting needs a password, and there are two
  reasonable options:
  - **Reset it** to a new password as part of the conversion (`ALTER USER 'querki_dba'@'%' IDENTIFIED
    WITH caching_sha2_password BY '<new password>'`), and record the new one wherever prod's credentials
    are kept.
  - **Leave it unconverted.** It then can't log in after 8.4. That's acceptable if nothing uses it any
    more. If something turns out to need it later, reset its password as `dba`.
- **Whatever logs in as `querki_dba`** (scripts, a GUI client, scheduled jobs) must support
  `caching_sha2_password` after conversion. MySQL clients and Connector/J from 8.0 onwards do; very old
  tools don't. If you don't know what uses it, converting it and seeing what complains is the honest
  test, and resetting the password undoes it.

Re-run both checks against prod before its upgrades. Prod's data, and possibly its parameter group,
differ.

## Why: parameter groups

A DB parameter group belongs to one major version (its **family**), so the 5.7 group can't carry
forward. Each hop gets a new group, attached on the same Modify screen as the engine version change. An
8.0 group can't be attached to a 5.7 instance beforehand. After the upgrade the Configuration tab shows
the group as **in-sync**; **pending-reboot** means one reboot is needed for the values to take effect.

**The intended configuration** is what the CIO's original prod 5.6 parameter group set:
`character_set_server=utf8`, `collation_server=utf8_bin`, `innodb_log_file_size=671088640`,
`max_allowed_packet=1073741824`.

**Test's starting point:** `default.mysql5.7` and `default:mysql-5-7`. The `--source user` listing
reported exactly those four values. (Earlier versions of this doc called them "RDS's own 5.7 defaults".
Matching the CIO's group down to the log file size makes that very unlikely: they're almost certainly
the same deliberate configuration, though it's unclear how they came to be in a group listed as
`default.mysql5.7`. It made no difference to test's upgrade.)

**Prod's starting point:** `default.mysql5.7-db-…-upgrade`, which RDS created automatically when it
forced prod from 5.6.51 to 5.7.38. That group sets **nothing**, so the CIO's settings were silently
dropped and prod has run on MySQL's built-in 5.7 defaults since: `latin1` / `latin1_swedish_ci` and a
16 MB `max_allowed_packet`. Two lessons from this:
- **An empty or short `--source user` listing doesn't tell you what the server is running with.** Always
  check the live values (B3's `SELECT`).
- **The live values aren't necessarily the intended ones.** Prod's `latin1` was an accident, so its new
  groups **restore the intended configuration** (the same as test's) rather than pin the accident.
  The reasoning:
  - It's the configuration test validated on 8.0 and 8.4, and makes B4 and C4 identical for both
    environments.
  - It's what the system was designed for: the schemas date from the `utf8` 5.6 era.
  - The change is low-risk. The server charset only sets *defaults* for new objects and for clients
    that don't choose a charset. Every Querki table is created with an explicit `DEFAULT CHARSET=utf8`,
    and the app's connections set their own charset (Connector/J's `characterEncoding=UTF-8`), so app
    data never depended on it either way. Existing tables keep their stored charset regardless.

Left alone, each upgrade would attach RDS's default group for the new version, whose values may differ.
The custom groups exist to **set anything that changes behaviour** explicitly, and to let RDS's
per-version defaults handle pure tuning.

| Parameter | Pinned? | Why |
|---|---|---|
| `sql_mode` | yes | Keeps today's non-strict mode. See below. |
| `character_set_server` | yes, `utf8` (shown as `utf8mb3` in 8.x), in both | The intended value. 8.x's stock default is `utf8mb4`. Setting it stops the server-level charset changing silently under the app; moving to `utf8mb4` is the charset project's job. 8.0 accepts `utf8` with a deprecation warning. On prod it replaces the accidental `latin1`. |
| `collation_server` | yes, `utf8_bin` / `utf8mb3_bin`, in both | Has to agree with the charset. On prod it replaces `latin1_swedish_ci`. |
| `max_allowed_packet` | yes, 1 GB (the maximum), in both | Thing properties are serialised into `MEDIUMTEXT` columns of up to 16 MB, so a lower value could make big saves fail. Prod's accidental 16 MB is uncomfortably close to that. Raising it is purely permissive: it can only let through something that fails today. |
| `innodb_log_file_size` | **no** | It sets the redo log size, which affects write performance, not behaviour. Deprecated in 8.0.30+ in favour of `innodb_redo_log_capacity`, and RDS sizes the redo log per instance class, so a copied 5.7-era value could fight with that. |
| `default_authentication_plugin` | **no** | Removed in 8.4. The accounts are converted explicitly instead (C1). |

Other rules for building groups:
- Never carry `NO_AUTO_CREATE_USER` in `sql_mode`. It was removed in 8.0 and prevents startup. It
  appears in local's `sql_mode`, not RDS's.
- If a 5.7 parameter you're carrying over doesn't exist in the 8.0 family, it was removed or renamed.
  The common cases:
  - `query_cache_*`: the query cache was removed entirely, so skip these.
  - `tx_isolation` → `transaction_isolation`.
  - `innodb_file_format` and `innodb_large_prefix`: removed (8.0 always behaves as if they're on), so
    skip.
- Use one group per environment, so test and prod can differ later if needed.
- **Option groups** belong to a version too. With `default:mysql-5-7`, the Modify screen offers the next
  default (`default:mysql-8-0`, then `default:mysql-8-4`). A custom option group needs a matching one
  built per version.
- **The charset pins** (`character_set_server`, `collation_server`) are recorded in
  `charset_migration.md`. That project changes them, together with each schema's default charset.

### sql_mode

Test's `sql_mode` is **`NO_ENGINE_SUBSTITUTION`**: minimal and non-strict (as far as we know, RDS's 5.7
default). Keep it unchanged through the upgrade, so the app behaves the same afterwards. Check prod's
value in B1; it may differ.

- **Why it doesn't show up in the `--source user` listing:** RDS's own `mysql8.0` default *is*
  `NO_ENGINE_SUBSTITUTION`, so setting that value doesn't register as a change and the parameter keeps
  source `system`. That's not a failed edit. Check it per-parameter instead (the B4.3 query) and expect
  `NO_ENGINE_SUBSTITUTION | system`. The `SELECT @@global.sql_mode` after each hop is the real check.
- **Why the zero-dates check (16) fired:** non-strict mode allows zero dates. The data check found none,
  consistent with Querki never writing them (every write comes from a real `DateTime`).
- **Local dev and RDS have always run different modes.** Local Homebrew 5.7 used MySQL's stock strict
  default (`ONLY_FULL_GROUP_BY,STRICT_TRANS_TABLES,NO_ZERO_IN_DATE,NO_ZERO_DATE,ERROR_FOR_DIVISION_BY_ZERO,
  NO_AUTO_CREATE_USER,NO_ENGINE_SUBSTITUTION`), which is why only the local check flagged
  `NO_AUTO_CREATE_USER`. On RDS, `ONLY_FULL_GROUP_BY` isn't active, so the GROUP BY concern doesn't apply
  there as long as the value is kept.
- **Later cleanup, separate from this upgrade:** move RDS to 8.x's strict default `sql_mode`. The app
  has effectively run under strict mode locally for years, which lowers the risk. The remaining unknown
  is production *data*: non-strict mode silently truncates or coerces bad values instead of rejecting
  them, so strict mode could surface errors the app currently gets away with.

## Why: engine version naming and auto minor upgrade

RDS offers both plain versions (`8.0.46`) and **patch builds** (`8.0.46-rds.20260908`). A patch build is
the same MySQL Community release, rebuilt by AWS on that date with their fixes, typically security and
stability patches. The 5.7 instance followed the same pattern (`5.7.44-rds.20250508`). As far as the
pre-upgrade checks are concerned it's the same version: SQL behaviour, defaults and compatibility rules
don't change. Prefer the newest `-rds` build of the version you validated.

**Prod should run exactly what test validated, suffix included.** If a newer `-rds` build of the same
base version appears before prod's turn, using it is reasonable; just don't change the base version.

**Auto minor version upgrade**, if on, lets RDS move the instance to newer patch builds by itself during
maintenance windows. That's normally fine, but mid-migration it can quietly make test and prod drift
apart. Keep it off until both environments are on 8.4, then decide.

## Why: credentials management

The Modify screen's **Credentials management** offers **Self managed** or **Managed in AWS Secrets
Manager**. Choose **Self managed** and leave the master password blank, which keeps the current master
password (`dba` on prod, `admin` on test).

"Managed in AWS Secrets Manager" makes RDS generate a *new* master password, store it in an RDS-owned
secret, and rotate it automatically (every 7 days by default). That would change the password you use
in CloudShell, and it's an unrelated change best kept out of the upgrade, so that if something breaks
you know what caused it. It wouldn't affect the app: Querki connects as `querki`, using credentials from
its own Secrets Manager entry, which is separate from the RDS master secret. Moving the master password
to managed rotation is a reasonable hardening step for later, done on its own.

## Why: authentication

The pre-upgrade checks flagged accounts using `mysql_native_password`. That plugin is deprecated in 8.0,
so everything keeps working on 8.0, but it's **disabled by default in 8.4**, so any account still using
it can't log in after hop 2. Hence C1, done while on 8.0.

- **Use each account's existing password** in the `ALTER USER`, so neither the app's config nor
  Secrets Manager has to change.
- **Grant hosts:** on RDS the app connects from app hosts, so the grant host is `'%'` (test:
  `querki@%`; prod: `system_appuser@%` and `user_appuser@%`) or a VPC range, not `@localhost` as on a
  local install. Convert whatever host pattern the account
  actually uses (the C1.1 query shows it).
- **Leave AWS-internal and reserved accounts alone:** `rdsadmin`, `rds_superuser_role`, `mysql.sys`,
  `mysql.session`, `mysql.infoschema`. The `mysql.*` ones are locked reserved accounts that can't be used
  for login; the server operates them through an internal path that never does password authentication,
  so the disabled plugin has nothing to act on. (Locally, `mysql.infoschema` showed `caching_sha2_password`
  while the other two didn't, because it's new in 8.0 and was created fresh by the 5.7 → 8.0 upgrade.)
  `rds_superuser_role` is a role, and roles can't log in either. The checkers list these accounts
  anyway, because they enumerate by plugin without checking for locked or reserved status.
- **An un-converted app account fails loudly and immediately** after 8.4: the whole connection pool
  re-authenticates at once. That's why C8.3's restart and connection count are the decisive check.

## Why: TLS and caching_sha2_password

The app's JDBC URLs (in `test.conf` / `prod.conf`, not overridden in secrets) have no SSL parameters,
e.g. `jdbc:mysql://ae-test-querki-db01/querkisystem?characterEncoding=UTF-8`. Even so, the connections
use TLS: since 8.0.13, Connector/J defaults to **`sslMode=PREFERRED`**, which uses TLS whenever the
server offers it, and RDS always does. The connections are encrypted but **not verified** (`PREFERRED`
doesn't check the certificate).

That's enough for `caching_sha2_password`. Over any TLS connection, verified or not, the password goes
over the encrypted channel and no RSA key exchange is needed, so **no `allowPublicKeyRetrieval` flag is
needed on RDS**. Local differs: local MySQL has no TLS set up, so `PREFERRED` falls back to plaintext,
and that's where `allowPublicKeyRetrieval=true` comes in (see `local_mysql_upgrade.md`).

- **Confirmed on test (2026-11-21):** after converting `querki`, the app server was restarted and
  reconnected without problems. The restart matters: connections already open had authenticated before
  the conversion and would have kept working regardless.
- **Direct per-connection check:** this would show each connection's TLS version, but it needs
  `performance_schema`, which is **OFF on test**. With it off, the tables exist but are always empty, so
  the query returns an empty set rather than an error. Turning it on needs a parameter change and a
  reboot, which isn't worth it for this.
  ```sql
  SELECT t.processlist_user, t.processlist_host, s.variable_value AS tls
    FROM performance_schema.threads t
    JOIN performance_schema.status_by_thread s ON s.thread_id = t.thread_id
   WHERE s.variable_name = 'Ssl_version' AND t.processlist_user = 'querki';
  ```
- **Future hardening, not part of this upgrade:** set `sslMode=REQUIRED` in the test and prod configs, so
  TLS can't silently fall back to plaintext. Full `VERIFY_IDENTITY` would also need the RDS CA bundle in
  a Java truststore, and a connection by the real RDS hostname: the configs use short aliases
  (`ae-test-querki-db01`), which won't match the certificate.

## Why: the app's connection pool

Play uses HikariCP, which by default keeps a **fixed pool of 10 connections per database**
(`minimumIdle` defaults to `maximumPoolSize`, so they stay open even when idle). Querki configures two
databases (`db.system` and `db.user`), and nothing in the config overrides the pool size, so **each app
instance holds 20 connections**. Test showed about 20 `querki` connections, meaning one Elastic Beanstalk
instance. Prod's config uses a separate account per database, so each prod app instance shows about 10
`system_appuser` and 10 `user_appuser` connections. Prod's baseline (2026-11-22) was exactly that from
one client address, so it runs a single app instance.

Every app instance reconnects after each hop, all 20 connections at once. HikariCP retries on its own
after the outage. Restarting the app server (B8.3, C2, C8.3) makes it immediate and forces fresh
authentication.

## Why: what happens during the upgrade

During the Modify, RDS runs its own pre-checks, takes its own pre-upgrade snapshot (on top of your
manual one), upgrades the data files and system tables, and reboots, possibly more than once. Expect
tens of minutes for a database Querki's size. The status may cycle through **Upgrading**, **Rebooting**
and **Modifying** before settling on **Available**. The **Recent events** messages run roughly
"Performing pre-upgrade compatibility check" → "Database instance is being upgraded" → "Finished
upgrade" (exact wording varies).

If RDS's pre-check finds a problem, it **cancels the upgrade and leaves the instance unchanged** on the
old version, writing the reason to **`PrePatchCompatibility.log`**. That's why C3's community-checker
errors were safe to proceed past: the worst case is a cancelled attempt and a log to read.

## Why: downtime, Blue/Green and rollback

- **Snapshots:** RDS takes its own snapshot before a major upgrade, but take a **manual snapshot**
  immediately before each hop too (B5, C5), and wait for it to finish.
- **There is no in-place downgrade.** Rollback means **restoring the pre-hop manual snapshot into a new
  instance** and pointing the app at it. The aliases in the conf files would have to resolve to the new
  instance, or the configs would need a release. Know how long that takes before starting prod.
- **Downtime:** an in-place major upgrade isn't zero-downtime. On test the app was unusable for tens of
  minutes per hop.
- **RDS Blue/Green Deployment** is the lower-downtime alternative. It creates a "green" copy on the new
  version, kept in sync with the live "blue" instance by replication, which you can test against; then
  you switch over in about a minute. Switchover moves the endpoints, so the app's config doesn't change.
  - **Rollback:** before switchover, just don't switch. After switchover, the old instance is kept (and
    keeps billing) until you delete it.
  - **Requirements:** automated backups must be enabled. Some other prerequisites are checked when you
    create the deployment.
  - **Run the account conversion (C1) on blue** before creating the 8.0 → 8.4 green.
  - **The steps above don't cover it,** and it hasn't been tried here. Use it for prod if tens of minutes
    of downtime isn't acceptable, and read AWS's Blue/Green documentation first. The procedure differs
    from Modify.
- **Read replicas:** with the in-place path, RDS upgrades replicas after the primary. A Blue/Green
  deployment handles them as part of the green environment.
- **Automated backups** must be on, both for snapshot-based rollback and for Blue/Green.

## After each environment

- Run the full smoketest checklist. Watch the app logs specifically for driver, authentication and
  timezone errors.
- The `utf8mb4` charset migration is **not** part of this upgrade, and RDS won't convert existing tables
  itself. See `charset_migration.md` and the plan doc.
