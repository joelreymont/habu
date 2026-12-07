---
title: "Lay a record's sub-cell fields at their width"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:26:27.916027+01:00"
---

Problem: src/lib/sparql/syntax.f STRUCTURE node (:127) declares its two 32-bit fields a and b as whole cells (FIELD a n, FIELD b n) beside its packed cell, so a node measures 24 bytes where 16 hold it, though a FIELD of u32 now takes 4 bytes (docs/forth.md STRUCTURE). Acceptance: syntax.f's node declares a and b as u32 fields and measures 16 bytes, its LIMIT and OFFSET values in extra cells; every compile's SQL is unchanged; the suite passes. Depends: none. Claim: unassigned.
