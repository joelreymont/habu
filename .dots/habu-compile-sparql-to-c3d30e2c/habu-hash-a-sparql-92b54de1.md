---
title: Hash a SPARQL text in constant work memory
status: closed
priority: 2
issue-type: task
created-at: "2026-11-29T06:13:46.119596+01:00"
closed-at: "2026-11-29T06:26:30.276490+01:00"
---

Problem: write.f DIGEST allocates a SIPHASH state for every rel it hashes that has no digest yet, recursing into each piece's child rel, and the states live until the caller's cut (emit.f REL-HASH), so hashing a condition of k members takes k states from the work arena: at k=20 the merged count's OR condition overflowed the 16 KB work arena, whose next chunk counts toward the 1 MiB compile peak. Acceptance: hashing a rel holds at most one state per nesting level at a time, every digest unchanged, and the TEST-HEAVY families' peaks no larger. Depends: none.
