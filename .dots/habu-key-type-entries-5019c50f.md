---
title: Key type entries by exact spelling
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T23:49:36.149951+01:00"
---

Problem: a build's type entries live in BOOT:TYPES-WL, which folds case (PUBLISH-ALIAS src/habu/interpreter.f, HEAD-ENTRY src/core/checker.f), while type names are case-sensitive (docs/forth.md, signatures): `DEFLINEAR rql` and `DEFLINEAR RQL` load, yet a cold build rejects them E-DUPLICATE-DEFINITION at the require. Acceptance: two types whose names differ only in case build cold and warm as they load, warm byte-identical to cold. Depends: none. Claim: unassigned.
