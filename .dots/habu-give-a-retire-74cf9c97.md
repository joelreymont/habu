---
title: Give a retire by string its fact
status: open
priority: 2
issue-type: task
created-at: "2026-11-16T17:22:57.479355+01:00"
---

Problem: `XREF:UNDEFINE-NAME` (src/habu/xref.f:601, public) carries no checker fact, so the check does not follow it. With `: X ( -- n ) 1 ;`, `: U ( -- ) s" X" XREF:UNDEFINE-NAME ;`, `U`, `: P ( -- n ) X ;`, one a line, the load is E-UNDEFINED at `X` in P, and tools/check.f --verify-only exits 0.

Acceptance: the load, tools/check.f and --verify-only give the load's record for that program; a test pins it.

Depends: none. Claim: unassigned.
