---
title: "Release a SPARQL compile's memory on return"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T20:25:31.673820+01:00"
closed-at: "2026-11-30T22:12:44.942368+01:00"
---

Problem: src/lib/sparql/emit.f COMPILE-IN reads the store and plans in the parsed query's arena with no release, so each COMPILE of one parsed query adds its memory: 262,144 then 458,752 B. Acceptance: the second compile of a parsed query maps no more than the first, which emit-test asserts. Depends: none. Claim: unassigned.
