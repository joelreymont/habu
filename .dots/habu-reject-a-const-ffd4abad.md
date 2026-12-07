---
title: "Type a constant made by an expression in the check"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.518796+01:00"
---

Problem: the load gives a constant its value's type, and `--verify-only` does so only for a literal or another constant before `constant`. After an expression or a word (`5 >MS constant M`, `E-KEY constant L`, `SX:BYTES constant L`) and for a `BEGIN-STRUCTURE` size the check gives the constant the type `a`, which passes anywhere, so it accepts a program the load rejects: `5 >MS constant M  : T ( n -- ) drop ;  : X ( -- ) M T ;`.

Acceptance: the check gives such a constant the type the load does: a single word before `constant` gives the type its effect states, and an expression the type it leaves. Where the check cannot know the type it defers instead of accepting. A case in test/load-reject-diag-test.f, beside TEST-CONSTANT-TYPE, holds each shape in the load and the check.

Depends: none. Claim: unassigned.
