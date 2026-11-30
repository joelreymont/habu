---
title: Find what reading a SPARQL store costs per source
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T17:03:45.386800+01:00"
closed-at: "2026-11-30T19:41:53.095104+01:00"
---

Problem: src/lib/sparql/store.f READ-STORE runs on every compile and takes about 17 microseconds per description source (7.2 ms at 400); the name maps added for shapes and froms raised two Zen queries' peaks from 196,608 to 262,144 bytes. Acceptance: the cause of the time per source and of the added memory, measured, with Zen's own description; a fix brief follows. Depends: none. Claim: unassigned.
