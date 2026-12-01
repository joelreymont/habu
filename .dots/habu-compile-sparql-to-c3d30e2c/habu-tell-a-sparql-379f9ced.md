---
title: "Tell a SPARQL item's kind one way"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T20:50:37.735799+01:00"
blocks:
  - habu-split-sparql-emit-cd8e2c9d
---

Problem: an item's kind is told by its mode, a zero node, its data, a NULL-PTR table and its union flag (emit.f:466-507), so each reader rebuilds it from several fields. Acceptance: each kind is read from one place and every dispatch on it (FOLD, +ITEM-READS, +BUILT-READS, FOLD-ALL) reads that; the random corpus's statements equal and no compile's peak rises. Depends: habu-split-sparql-emit-cd8e2c9d.
