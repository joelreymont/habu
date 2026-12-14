---
title: "Keep an unsigned helper's copies apart in its record"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:07:20.982811+01:00"
---
Problem: with per-copy charging (each copy charged what its own inputs are handed), a literal passed to an unsigned helper that both keeps and runs it is still rejected: the helper's record (E-FLOWS-SAVE, ES-TASK in src/core/checker.f) joins its copies' flows onto its numbered input, so the input is saved as kept and also handed renders (/tmp/jerry-bugs/census/min/a2.f; the 9 RUNHAND programs in /tmp/jerry-bugs/safe-census.txt). Acceptance: a2.f and the 9 RUNHAND programs load; the record keeps what each copy is handed apart from what is kept (the saved record format changes; hard cutover, obj/<stamp> separates engines); a warm build gives the cold build's verdicts and messages (--read-back-facts); unsafe twins (the helper's kept copy handed renders by its keeper) stay rejected; the 9351 checker programs change verdict only in RUNHAND. Depends: habu-judge-a-kept-8633db58.

Paused: Joel's interview answer 2026-12-12 put real-load costs first; resume when he says.
