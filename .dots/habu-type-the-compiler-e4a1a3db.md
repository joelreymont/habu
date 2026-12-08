---
title: "Type the compiler's index tables"
status: open
priority: 3
issue-type: task
created-at: "2026-12-08T01:28:50.013073+01:00"
---

Problem: three tables of the SPARQL compiler pack their elements by hand where the language states them: digests.table, a byte array of 4-byte slots (src/lib/sparql/emit-plan.f: SLOT, INDEX-ENTRY), grouping.firsts and grouping.rests with ENTRY@ and ENTRY! (src/lib/sparql/emit-branch-aggregate.f), and the intern tables' 12-byte slots of a u32 index and an 8-byte hash (src/lib/sparql/syntax.f: INTERN-BYTES, PROBE, PLACE; EACH-TERM in emit-candidate.f). Joel: a program states types, never widths the language knows. Acceptance: each is a typed array or vector, the intern table as two where one STRUCTURE would pad; no word computes a width or an offset of an element; statements unchanged, no compile peak up by more than one 64 KiB chunk. Depends: none.
