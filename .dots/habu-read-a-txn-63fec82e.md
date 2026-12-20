---
title: "Read a transaction's own tree pages unchecked"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T20:41:44.220416+01:00"
---

Problem: READ-PAGE (src/lib/db.f, generated, TREE? then READ-SEALED) reads and checksums a tree page past COMMITTED-END on every read in the transaction that wrote it (bulk-built or staged tree pages), the pattern Habu 'Read a transaction's own body pages from the map' fixed for body pages; unmeasured. Acceptance: first a measurement on Zen (a start trim or a bulk build) of READ-PAGE sealed reads past COMMITTED-END; if they are material, READ-PAGE answers such a page from the writer's map as BODY-PAGE does for its own body pages, with lean-habu's render and proofs, and a db test shows no sealed read of them. Depends: none. Claim: unassigned.
