---
title: "Partition a SPARQL scan's leaves in one pass"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T01:46:41.510528+01:00"
---

Problem: src/lib/sparql/emit-branch-aggregate.f finds which leaves of a grouped union share a scan by comparing pairs: SHARE-FROM? over every pair of leaves, SHARES-SCAN? per leaf over the leaves after it, ALIKE and UNPIVOTED per scan over every leaf after its first, so the compile is quadratic in a store's sources. Acceptance: each leaf finds its scan by hashed lookups of its FROM text and keys, in one pass; statements unchanged; compile time linear in the sources. Depends: none. Claim: unassigned.
