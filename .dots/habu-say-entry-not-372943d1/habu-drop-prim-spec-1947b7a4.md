---
title: "Drop PRIM-SPEC:ROWS-WRITE after the next install"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-07T03:10:48.253292+01:00"
closed-at: "2026-12-07T03:13:59.183093+01:00"
---

Problem: src/habu/prims.f keeps ROWS-WRITE, another name for ENTRIES-WRITE, because the installed hb's build looks it up in the tree it builds (tools/hb-build-core.f TREE-WORD, docs/bootstrap.md 'Staged hosts'); dropping it before an hb that looks up ENTRIES-WRITE is installed stops every build of master with the installed hb (E-TREE-WORD). Acceptance: once the installed hb's REVISION is at or past ed1110fa, ROWS-WRITE is gone from prims.f and the installed hb builds master. Depends: none. Claim: unassigned.
