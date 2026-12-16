---
title: Copy a word that divides by a constant in tier 0
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T21:34:32.780826+01:00"
---

Problem: tier 0 never copies a word whose steps divide (UNSTEPPED? excludes op 4, src/compiler/t0.f), so REC>INDEX and XREF-ADDR>INDEX (record address to index, dividing by the 48-byte record; 17 and 11 callers, called on every bind) stay calls after dbase@ became inline (change lxmnqlykvttq). Acceptance: a division by a constant can be stepped (or the record index computed without one), so those words are copied into their callers; the 9351 programs identical; the Zen load's instructions lower; stage 3 = stage 4. Depends: habu-inline-dbase-in-87df79bd.
