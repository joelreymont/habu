---
title: "Measure Zen reads on a load fixture at Zen's schema"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T19:13:48.860570+01:00"
---

Problem: the load fixtures Zen reads are measured on are behind Zen's schema: spark zen-test's carl_load36 is at control.schema_version 65, below the 79 sql/code.sql upgrades from, and neubau's carl_load36u at 90; neither has quad_base (Zen sql/upgrade step 068), which live Zen at 113 has, so a probe of a base stored late in quad seq-scans 15.4M rows there (zq-sap:156 on base 125: 538,000 buffers, 1.8 s) where live has an index. Acceptance: a fixture of the same 36 bases at Zen master's schema version with every index sql/schema.sql makes, on the server Zen suites run on; the Zen corpus timed on it. Depends: none. Claim: unassigned.
