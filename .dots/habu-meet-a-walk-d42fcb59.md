---
title: "Meet a walk's start in each source's column"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:57:41.743314+01:00"
---

Problem: a property-path walk meets its start once, at the union of its step sources, in the union's shape (src/lib/sparql/emit-walk.f STEPS and +WALK-ROOTS): from a constant object the sources' objects differ in shape, so the start is met on the generic term column and every source is scanned. `?s !(rdf:type)? <O>` on Zen's tenders store read 2,589,099 buffers in 18.6 s; with only the sources that can hold the start it read 25. Acceptance: at every step of ?, + and *, each source meets the start in its own column for the start's shape and a source that cannot hold it takes no part; that query probes an index per source; answers unchanged; no statement longer for walks this does not touch. Depends: none.
