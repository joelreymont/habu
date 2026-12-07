---
title: "Lay a record's sub-cell fields at their width"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T08:26:27.916027+01:00"
---

Problem: docs/forth.md:497-503 keeps a STRUCTURE whole cells, one cell per FIELD, so FIELD a u32 takes 8 bytes: a node of a packed cell and two u32 fields measures 24 bytes, and the SPARQL parser's 16-byte node (src/lib/sparql/syntax.f STRUCTURE node) can hold its two 32-bit fields only as bytes of a BUFFER read with LE:U32@, stating widths the language knows (Joel 2026-11-11: a program states types, never widths the language knows); 114 FIELDs of u8, u16, u32, bool or char under src/ each take a cell. Acceptance: a FIELD of a type narrower than a cell takes its width at its alignment; syntax.f's node declares a and b as u32 fields and measures 16 bytes, its LIMIT and OFFSET values in extra cells; every record whose cells something reads raw or hands to C keeps working, and the suite passes. Depends: habu-move-a-u16-4dd2bc58. Claim: unassigned.
