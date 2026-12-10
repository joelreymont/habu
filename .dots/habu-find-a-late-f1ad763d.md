---
title: Find a late join by its kept digest
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:20:49.224065+01:00"
---

Problem: src/lib/sparql/emit-binding.f JOIN-TEXT= recomputes REL-HASH of every late join a lookup scans, and LATE-JOIN-OF's +INDEXED closure of every entry it indexes, so a scan costs 3.5k-69k instructions per lookup (/home/joel/carl-briefs/zen-load/scanm-report.txt). Acceptance: each late join's digest is computed once, when it is made; one REL-HASH per LATE-JOIN-OF call; statements identical; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
