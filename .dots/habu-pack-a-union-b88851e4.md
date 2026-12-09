---
title: "Pack a union region's block tails"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T18:57:27.359534+01:00"
---

Problem: a union group's own region (UNIONS-REGION, OWN-REGION, src/lib/sparql/emit-item.f; ADOPT-REGION, src/lib/sparql/region.f) is adopted with its fill block's unused tail, which nothing takes after: at emit-test's union nest k=48, 140,016 of the 445,440 bytes 96 adopted regions hold are such tails; whole-call peaks against the tree before union regions (hj1r, /home/joel/carl-briefs/zen-load/ebf2-report.txt): union nest k=127 +196,608 and k=48, graph count k=252 and listed k=47 +65,536 (rejected compiles), last branch k=151, 400 sources optional union k=82 and 256 role graphs k=251 +32,768 (accepted). Acceptance: no compile's whole-call peak above that tree's by more than one 64 KiB chunk; statements identical; no accepted limit down. Depends: none. Claim: unassigned.
