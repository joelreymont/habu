---
title: Judge an exit between create and does>
status: open
priority: 2
issue-type: task
created-at: "2026-11-25T20:33:01.861150+01:00"
---

Problem: with `: DF ( -- ) create exit does> ( -- n ) @ ;`, `DF W1`, `: U ( -- n ) W1 ;`, one a line, the load and tools/check.f are E-MISMATCH at `W1` 3:14, since the clause never runs and W1 is a plain created word; --verify-only is rc 0. docs/forth.md:960-969 asks for a `create` before any `exit` and says nothing of an `exit` between `create` and `does>`, after which the clause is dead.

Acceptance: the load, tools/check.f and --verify-only reject DF at one place with one record, and docs/forth.md says so; a test pins it.

Depends: none. Claim: unassigned.
