---
title: "Store a grown store's base before a fork can see it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:34:53.932491+01:00"
---

Problem: a checker arena's grow (ARENA-BYTES-GROW, src/core/arena-alloc.f) unmaps or moves the old store before its caller stores the new base, so a fork from another task in that window gives the child a base into unmapped memory, and a fork child does run the checker (test/code-window.f :56). dynamic-storage.f ENLARGE closes this by storing inside ACROSS-FORK. Acceptance: no fork child can see a checker arena's cell naming unmapped memory; shown by reading every grow path and by the fork tests. Depends: habu-grow-a-checker-7f38d477.
