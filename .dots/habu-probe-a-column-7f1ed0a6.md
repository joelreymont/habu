---
title: Probe a column only where an index serves it
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T22:55:56.198775+01:00"
---

Problem: the SPARQL compiler takes every bare column as one an index serves: ALL-INDEXED (src/lib/sparql/emit-table.f:1438) marks every column, and ARM-PROBED? and INDEXED-VAR? (src/lib/sparql/emit-union.f) test BARE-COLUMN? alone; a store's column slot declares `"indexed"` (src/lib/sparql/store.f:99), which only walks read (INDEXED-IRI?, emit-walk.f). The corpus fixture's f.e.oi (test/sparql/corpus/fixture.sql) has no index, so a decision taken for an index (a per-row probe, a FILTER moved into a fence) reads it as if it had one: RV2-union-order meets its union's column over f.e.oi outside the union. Acceptance: every compile decision that relies on an index reads the store's declaration, shown on a corpus fixture column without one; no corpus statement reads more rows or costs more than a tenth more instructions. Depends: Zen's zen-declare-the-indexes-491d00fd on Zen's master, or every Zen index decision switches off.
