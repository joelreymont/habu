---
title: Compile zq-tender 341 and 351 without a fault in SIDE
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T20:36:00.085461+01:00"
---

Problem: /home/joel/carl-briefs/tools/sparql-explain.f with the public hb, base tenders, faults on the SPARQL of zq-tender lines 341 and 351 (corpus /home/joel/carl-briefs/zen-load/corpus/zq-tender.jsonl) right after its plan step: error[E-MEMORY-FAULT] at address 0x27 in SIDE; the first run of the same query succeeded. Acceptance: both compile and run every time sparql-explain.f runs them, statements equal to the first run's; a test that faulted before passes. Depends: none. Claim: unassigned.
