---
title: "Keep one SPARQL key set's scratch at a time"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T23:19:56.007219+01:00"
closed-at: "2026-11-30T23:24:19.809553+01:00"
---

Problem: src/lib/sparql/store.f READ-VALUES leaves each key set's read and order vectors in work until the compile cuts it, and KEEP-SORTED copies the members into a second array: a store with three key sets of 4,101 members, compiled with the worst keyed query, maps 1,327,104 B, past the 1 MiB every compile may map. Acceptance: emit-test compiles the worst keyed query on a store of three such key sets within 1 MiB. Depends: none.
