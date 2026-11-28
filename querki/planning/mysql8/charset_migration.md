# Charset Migration: utf8 (utf8mb3) → utf8mb4

**Status: deferred / not started.** Split out of the MySQL 5.7→8.4 upgrade because it's a separate
concern with its own scope. This doc captures what we know so it isn't lost.

## Why it's deferred, not urgent

`utf8mb3` (what our `DEFAULT CHARSET=utf8` tables actually are) works fine on MySQL 8.4 — it's
*deprecated*, so you get warnings, but nothing breaks. It's therefore **orthogonal to the version
upgrade** and can happen on its own schedule. The pre-upgrade check flagged it as a warning, not an
error (see [`local_mysql_upgrade.md`](local_mysql_upgrade.md)).

The user-visible payoff is the ability to store characters outside the Basic Multilingual Plane —
emoji, some rare CJK — in text fields. If that has never been needed, there's no data-loss pressure.

## Why it's a real project and not "flip four DDLs"

The charset is set in **three** places, and existing data doesn't move on its own:

1. **System DB tables** (`User`, `Identity`, `Spaces`, `SpaceMembership`) — created by
   **`scalajvm/conf/evolutions/default/all.sql`**, the hand-run bootstrap script (see the inventory's
   "System-schema bootstrap" section). This is where the *user-facing* text lives: display names,
   handles, Space names/display. **This is the important one for the emoji payoff** — the per-space
   tables below only hold serialized property blobs.
   - Good news: Play's automatic evolutions are **not** active (no `evolutions` module in `build.sbt`),
     so there's no checksum enforcement — `all.sql` can be edited freely. Only new installs run it.

2. **Per-space / per-user content tables** — created by Querki's own evolution system:
   - `SpaceManagerPersister.scala` (~line 109) — the `s<oid>` thing table
   - `Step4.scala` — `c<oid>` conversations
   - `Step5.scala` — `uv<oid>` user values
   - `UserStep1.scala` — `note<oid>` notifications
   These are safe to change (version-tracked, not checksum-tracked; existing spaces don't re-run them),
   but changing them only affects **newly created** tables. These hold `props`/`propValue` blobs, not
   display strings.

3. **Existing tables** — neither of the above retrofits data already on disk. Converting existing tables
   needs `ALTER TABLE … CONVERT TO CHARACTER SET utf8mb4` per table: a handful of System tables, plus
   potentially many `s<oid>`/`c<oid>`/`uv<oid>`/`note<oid>` tables in the User DB. An RDS engine upgrade
   does **not** do this for you.
   - **Scale, as measured by the pre-upgrade checks:** test has dozens of affected tables, but **prod
     has thousands** (e.g. `querki_user_prod_db.uv9v5kfrx`). Plan the prod migration as a scripted batch
     job, perhaps in chunks, not a hand-run list. Many of those tables are legacy (old-style Spaces and
     their `_Backup<n>` copies), so check first whether they're still needed at all. Dropping dead
     tables could shrink the job considerably.

## Scope checklist (when this project runs)

- [ ] `all.sql`: change System-table DDL to `utf8mb4` (and consider fixing the historical numbered
      `.sql` files for consistency, though they don't execute).
- [ ] The four app-code DDLs above: `DEFAULT CHARSET=utf8` → `DEFAULT CHARSET=utf8mb4`.
- [ ] **Server-level settings on RDS:** the 8.0/8.4 parameter groups set
      `character_set_server=utf8` (`utf8mb3`) and `collation_server=utf8_bin` (`utf8mb3_bin`) in both
      environments, the intended configuration. This project should move them to `utf8mb4` and a
      matching `utf8mb4` collation, and decide whether to keep binary (`_bin`) comparison semantics.
      Also change each schema's default charset (`ALTER DATABASE … CHARACTER SET utf8mb4`), since the
      pre-upgrade check showed `querkisystem`/`querkiuser` default to `utf8`.
- [x] **Possible `latin1` tables on prod.** *Checked 2026-11-22: none. All prod schemas and tables are
      `utf8`.* From its forced 5.6 → 5.7 upgrade until the MySQL 8 upgrade,
      prod's server default was accidentally `latin1` / `latin1_swedish_ci`; the upgrade restores `utf8`.
      Querki's DDL always sets `DEFAULT CHARSET=utf8`, so there probably aren't any `latin1` tables.
      Anything created *without* an explicit charset during those years would be one, though, and the
      upgrade checker only reports `utf8mb3`. Check prod's schemas and tables:
      ```sql
      SELECT schema_name, default_character_set_name, default_collation_name
        FROM information_schema.schemata WHERE schema_name LIKE 'querki%';
      SELECT table_schema, COUNT(*) FROM information_schema.tables
       WHERE table_schema LIKE 'querki%' AND table_collation LIKE 'latin1%' GROUP BY table_schema;
      ```
      Any `latin1` tables need different conversion handling from `utf8mb3` ones.
- [ ] **H2 compatibility check (confirmed needed):** `scenario.conf`, the environment the mid tests
      (`sbt ftst`) run in, points both `db.system` and `db.user` at in-memory H2
      (`jdbc:h2:mem:…;MODE=MYSQL`). So these `CREATE TABLE`s *do* run through H2 in tests (evolution
      `doEvolve` isn't skipped in in-memory mode). Confirm H2's MySQL mode accepts
      `DEFAULT CHARSET=utf8mb4` before treating the DDL change as test-safe, and check whether the unit
      tests (`sbt utst`) exercise these DDLs too.
- [ ] Migration script for existing tables (`ALTER TABLE … CONVERT TO CHARACTER SET utf8mb4`), covering
      both System and User DBs, run per environment.
- [ ] Watch index key lengths on conversion. (Current DDLs index only numeric/temporal columns, no
      `VARCHAR`, so today there's no 767-byte-prefix risk — re-verify if any string index is added.)
- [ ] Verify emoji round-trips end to end (display name, comment) after conversion — this is the
      acceptance test that the migration actually delivered the payoff.

## Cross-references

- [`mysql_upgrade_plan.md`](mysql_upgrade_plan.md) — action item 5 points here.
- [`mysql_inventory.md`](mysql_inventory.md) — "System-schema bootstrap" section explains `all.sql`.
