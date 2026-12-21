---
title: "Drop pg ARENA-ENSURE's forged-only guard"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T14:51:31.247236+01:00"
blocks:
  - habu-run-the-pg-4239df92
---

Problem: src/lib/pg.f ARENA-ENSURE's guard `extra MEM-MAX-N slot ARENA-U@ - >` throws E-CAPACITY only for a forged length: src/lib/pg-test.f's case "a stale name outlasts a flight that leaves before its Close is read" reaches it by forging `BIG$ STR:DATA MEM-MAX-N 1- >str`, and AGENTS.md "No runtime checks" says a guard only forged data reaches goes. Acceptance: the guard goes, and that case fails its PREPARED-RUN by a real error, not a forged length, and passes. Depends: habu-run-the-pg-4239df92 (the pg suites cannot run until a host test server runs). Claim: unassigned.
