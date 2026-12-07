---
title: Lower the nested EXISTS and OPTIONAL peaks
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:26:11.390756+01:00"
---

Problem: exists-optional-filter k=72 (peak 589,824) and exists-optional-filters k=70 (753,664) in src/lib/sparql/emit-test.f peak at their deepest nesting, where each level's own first request finds too little room in the block it inherits and takes a fresh block (src/lib/sparql/region.f REGION-ALLOC): no region in either nest asks for memory while its child is open, so the lent state is not the cause. What fills each level's block (live records, or the old bytes a copying resize leaves) is not measured. Acceptance: those two peaks fall; no heavy family's peak rises; every emit-test compile's SQL unchanged. Depends: none. Claim: unassigned.
