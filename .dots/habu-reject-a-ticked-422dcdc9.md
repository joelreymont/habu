---
title: "Follow a ticked parsing word's operand as the load does"
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T17:22:57.539756+01:00"
---

Problem: the check does not follow `execute` of a ticked parsing word as a parsing call. With `: p ( -- ) parse-name drop ;`, `' p execute nosuchword`, `1 .`, one a line, the load prints 1, since p reads `nosuchword` as its operand; tools/check.f and --verify-only are E-UNDEFINED at `nosuchword` 2:13. The same holds where a word runs it: with `: RUN ( [ -- ] -- ) execute ;`, `' p RUN {abc}` loads and --verify-only is E-UNDEFINED at `{abc}`.

Acceptance: tools/check.f, plain and --verify-only, rejects neither program; with `nosuchtwo` in place of the first's `1 .`, its first record is the load's, E-UNDEFINED at `nosuchtwo`; a test pins both.

Depends: none. Claim: unassigned.
