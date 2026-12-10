---
title: Decide an equality across disjoint roots while compiling
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:43:26.335951+01:00"
---

Problem: store.f:34 makes different shapes' terms disjoint unless one is within the other, yet an = or sameTerm between IRIs of two disjoint roots compiles to sparql.equal over every pair: on a two-root store (/tmp/carl-unkeep3/x-store.json, f.id2 disjoint) rootw and rootstw run about 2,000 x 3,000 sparql.equal calls per outer row and pass 10 s on every tree (carl-briefs/zen-load/unkeep5-report.txt, 'Outside this lane'). Acceptance: such an equality compiles to false, rootw and rootstw read what a false test reads, a test fails on the old form. Depends: none. Claim: unassigned.
