---
title: "Index each lookup from its measured crossover"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.547199+01:00"
---

Problem: src/lib/sparql/emit-plan.f SCAN-MOST (32) is one floor for every +INDEXED caller, but the measured crossovers differ (/home/joel/carl-briefs/zen-load/scanm-report.txt and /tmp/carl-scanm/tables): conditions between 16 and 24 entries, columns between 4 and 8, gathered unions at or below 8, late joins at 0 while a scan rehashes every entry (habu-find-a-late-f1ad763d); filter spans (emit-reads.f ~:795, :802) and merges (emit-binding.f ~:1889, :1896) always index and were not measured. Acceptance: each of these lookups scans up to its measured crossover (late joins measured after f1ad763d; spans and merges measured first) or one constant shown within 1 in 10,000 of each; statements identical; no corpus case slower past 1 in 10,000. Depends: habu-find-a-late-f1ad763d.
