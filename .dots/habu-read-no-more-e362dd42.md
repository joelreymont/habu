---
title: Read no more rows than master on the path stack
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T11:54:43.605987+01:00"
---

Problem: measured on the corpus fixture (/tmp/carl-pm2/m2.out, base = master, new = the path stack vszrmrnm..wrpqxqwo), pd4-F3 reads 72 -> 67,370 rows (f.lk 26 -> 67,280) and pd4-x2 371 -> 1,026: the walk runs from the bound seed ?m through ^<urn:d>, reading f.lk by its unindexed v, where pd4-F3's far end is a constant. Acceptance: both read master's rows or fewer with equal answers; the cause named at the words that choose the walk's start. Depends: none. Claim: unassigned.
