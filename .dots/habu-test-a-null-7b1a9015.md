---
title: Test a NULL column text across a chunk end
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.214711+01:00"
---

Problem: the UNIONS case in src/lib/sparql-test.f (about :2127) says one NULL column's text crosses a chunk end and takes two pieces, but no NULL chain in sparql-test splits a column: a column text that fits a 32-byte piece (SHORT?, src/lib/sparql/statement.f:219, MOVE-OPEN) moves whole into the new chunk, so only one longer than 32 bytes splits. NULL-CHAIN's finding of a run's pieces by its columns' ends (src/lib/sparql/emit-table.f) has no test. Acceptance: a case whose NULL column text is over 32 bytes and meets a chunk end, failing where the run is found by pieces; the comment says what the case does. Depends: none.
