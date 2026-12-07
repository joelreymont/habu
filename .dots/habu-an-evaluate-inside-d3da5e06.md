---
title: "Test the place of a rejection below a listed source"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T17:23:37.865464+02:00"
---

Problem: no test holds the place of a rejection inside a definition in a file that a listed source loads. tools/check-core.f:678 labels a `--source-list` run `<source-list>`, so a record that falls back to the run's label names no file. The two tests that pass `--source-list` (test/diag-position-test.f:3499 and :3653) reject a top-level token on line 1 of the first listed file.

Acceptance: t.f loads q.f with `s" <path of q.f>" required`, and q.f holds a definition rejected past its first line. `tools/check.f -- --json-errors --source-list base.f t.f` names q.f and the token's line, column and bytes in q.f, as `bin/hb --load base.f t.f` does. The same holds when the definition is in t.f itself, the second listed file. test/diag-position-test.f holds both.

Depends: none. Claim: unassigned.
