---
title: "Check that a note's outputs are its inputs"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:31:10.969070+01:00"
---

Problem: src/habu/link-band.f NOTE-TABLE takes names only, so a note whose stack effect leaves other values than its inputs is skipped by a stripped link and crashes the program at run time (E-STACK-BOUNDS seen with an engine and tree that disagree on SRCLOC:SPELLED's shape, review of 9c06a3ea, 2026-12-10). Acceptance: a stripped build refuses, with a stated reason, a note whose outputs are not its inputs; tested. Depends: habu-src-root-named-0cfdc582. Claim: unassigned.
