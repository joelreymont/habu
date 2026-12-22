# test — the native test suite

`caffeinate -i bin/hb --load test/run.f </dev/null` runs the full native test
suite; `bin/hb --load test/run.f -- name ... </dev/null` runs only the named
tests. `gate-stdlib.f` loads
the tests of `gate-stdlib-cases.f`, which adds `gate-arm-cases.f` on an arm64
host, and runs them in `gate-pool.f`'s process pool.
`load-graph.f` reads the tests' load graph, which `gate-entry-guard.f` walks.
Keep stdin at end of file: the tests' process groups inherit it, and a read
from a terminal stops them with SIGTTIN. Give a run its own `TMPDIR` outside
the checkout: jj snapshots a file a run leaves there that `.gitignore` does not
name into the working-copy commit.
A test of a change to a file baked into hb runs on a candidate engine built
from the tree ([docs/bootstrap.md](../docs/bootstrap.md#what-the-engine-carries)
"What the engine carries"): the installed hb runs its own copy of the file.
The tests run on the checkout's `bin/hb`, whatever engine loads `test/run.f`:
copy the candidate there first. Before any test, the run stops when
`bin/hb --sources` does not match the checkout's files; `--any-engine` before
the test names (`-- --any-engine name ...`) runs the tests on it anyway. A test
of a checker change runs on the engine the candidate builds (a second stage):
the candidate's records of its own words come from the checker that built it,
so a candidate built by another engine can accept what its own checker rejects
(one built that way accepted diag-position's `parses: W 11`, which the tree's
second stage rejects).

- `compiler/` — compiler, capture and image tests; `wasm/`, `browser/` — Wasm
  and browser-host tests; `db/` — the PostgreSQL test harness;
  `policy/` and `fixtures/` — subjects other tests load.
- Non-Habu files are device peers (`*.py`, `wasm/*.mjs`, `browser/*.mjs`).
- On Linux with snap Chromium, the `google-chrome` a `-- --chrome` check finds
  on PATH must be a script that execs the snap's own binary
  (`/snap/chromium/current/usr/lib/chromium-browser/chrome`), not
  `/snap/bin/chromium`: the snap's confinement gives Chrome a private `/tmp`,
  so a peer never finds the profile's `DevToolsActivePort`.

## Writing tests

A test earns its place by a user-visible failure no other test catches. The
suite runs in two to three minutes, five at most.

- Test end to end, through the real load path, each test ending in a
  repeatable artifact. Never write unit tests after the code.
- The suite keeps the self-build fixpoint, one rejected program per type rule,
  programs at boundaries hb's own build never reaches, a capacity limit a real
  program can reach and a rejection of a malformed saved file, made by
  corrupting the file on disk. It drops tests of what the self-build proves, of
  machinery being replaced, of one tool agreeing with another, of the harness,
  of in-memory state no real input reaches (a hand-built table, a forged token,
  a patched code byte), and lints; redundant assertions, implementation
  mirrors and change detectors go too.
- A failing test of a target whose turn has not come is switched off with
  `[if]`, and a platform's tests are switched by platform; a test is deleted
  only when it is not load-bearing.
- Run compatible cases in one loaded tool or built program; start a fresh
  process or build only when that boundary is under test, and say why beside
  it. Never split a slow test to meet a limit: remove repeated work and share
  setup.
- The files of one suite entry load into one image in order: each is
  package-scoped, safe to load twice and closes its package by its last line,
  and its fixture names carry its own tag.
- A CLI tool that reads argv is spawned, never included; its assertions live in
  an argv-free `-test.f`. `SUBJECT:RUN` starts a fresh `hb`, which knows only
  what the case's source requires.
- A spawned `bin/hb` is given what it runs: with no argument it reads its
  program from stdin, and a pipe left open blocks it.
- A hang is named by its WAIT line, never ended by a clock, and no clock of a
  test's own decides its outcome: a test of a deadline the code under test
  keeps asserts that deadline, and a failing test is never fixed by raising a
  deadline, retry count or sleep.
- A host runs one PostgreSQL server and no test starts another: a test that
  needs it runs under test/db/pg-cluster.f, in the database that run makes, through
  libpq's service `habu-test`.
- A test that needs another server starts a private one as its own child on a
  Unix-domain socket in its `HB_SOCK_TMP`, never through a launcher that
  daemonizes it, and stops it whatever its cases do.
- No test creates a tree or path Finder cannot delete.
