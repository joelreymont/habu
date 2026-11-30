---
title: Read a SPARQL key set at its exact size
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T21:24:11.027377+01:00"
closed-at: "2026-11-30T21:32:44.405463+01:00"
---

Problem: src/lib/sparql/store.f reads a key set's members into two doubling scratch vectors, copies them and builds a name map of 80 B a member kept through the emit: 4,101 members cost 1,245,560 B (repro.f in 0) and peaks jump at powers of two. Acceptance: the store holds one exact array of members sorted by name, searched by halving; no scratch beyond an exact array and its index; a repeated member is rejected at its second place; repro.f in 4061 within one chunk of in 0. Depends: none.
