---
title: Treat 0= and 0<> alike on a NEWTYPE value
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T12:40:26.729618+01:00"
---

Problem: the checker accepts `0=` on a value of a public NEWTYPE from another package but rejects `0<>` on the same value with E-MISMATCH, though both test one cell against 0: reproducer /tmp/carl-newtype-probe zero.f (accepted) and z2.f (rejected), a.f declaring the type, run as its README.md says. Acceptance: both are treated alike by the rule docs/forth.md states for nominal values (the owner decides which), with a test of each. Depends: none. Claim: unassigned (Habu owner).
