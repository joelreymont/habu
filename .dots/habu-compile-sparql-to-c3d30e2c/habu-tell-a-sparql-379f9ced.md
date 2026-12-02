---
title: "Tell a SPARQL item's kind one way"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T20:50:37.735799+01:00"
---

Problem: an item's kind is told by its mode, a zero node, its data, a NULL-PTR table and its union flag (item, src/lib/sparql/emit-plan.f), so each reader rebuilds it from several fields. Acceptance: each kind is read from one place and every dispatch on it (FOLD, +ITEM-READS, +BUILT-READS, FOLD-ALL) reads that; the random corpus's statements equal and no store's summed or largest compile peak rises (a single compile's peak moves by a chunk either way when record sizes change the arena's packing). Depends: none.
