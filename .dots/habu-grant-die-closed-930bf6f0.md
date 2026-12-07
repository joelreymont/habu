---
title: Grant die-closed to the profiler alone
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:06:25.276222+01:00"
---

Problem: once the grouped object publish lands (dot habu-sync-build-objects-7c225eac), interpreter.f KEEP-DIE ends through die and nothing in INTERPRETER calls die-closed, but src/habu/prims.f:512 still grants it. Removing that grant, with or without its no-return axiom (src/core/checker.f:19426), fails the engine build: 'checker: the kernel object has no record for die-closed, which a no-return axiom names'; the PROFILER axiom (:19427) gets its kernel record only through the INTERPRETER grant. Acceptance: die-closed is granted to PROFILER alone and the engine builds and reproduces itself. Depends: habu-sync-build-objects-7c225eac. Claim: unassigned.
