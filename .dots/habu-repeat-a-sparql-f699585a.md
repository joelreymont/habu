---
title: "Repeat a SPARQL profile's instruction counts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:04:28.249986+01:00"
---

Problem: tools/sparql-profile.f:36-39 says a case's counts repeat, but three runs of the same engine (inline max/min, 5ceb5397) under `setarch -R ENGINE --load test/db/pg-cluster.f -- tools/sparql-profile.f` gave star60 instr 14365807, 14365945, 14365807 and bind240 106267201, 106267339, 106267339: 138 apart, in one or two cases a run; its parent's three runs were identical. Unverified guess: the two core types' counters (:40-43) are read one after another, so the read loop lands inside the window on one core type only. Acceptance: a case's instr is the same in every run of one engine, the cause fixed where it lies. Depends: none. Claim: unassigned.
