---
title: "Measure SCAN-MOST's crossover for each index"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.547199+01:00"
---

Problem: src/lib/sparql/emit-plan.f SCAN-MOST (32) claims past that many entries an index finds one faster than a scan, for conditions, columns, late joins and groups; no caller's crossover was measured. Acceptance: each caller's scan and index cost per lookup measured at entry counts around 32; the floor is the measured crossover per caller, or one constant shown within 1 in 10,000 of each; statements identical. Depends: none. Claim: unassigned.
