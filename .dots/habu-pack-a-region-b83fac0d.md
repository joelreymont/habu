---
title: Pack a region whose block is lent
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:26:11.390756+01:00"
---

Problem: exists-optional-filter k=72 (peak 655,360) and exists-optional-filters k=70 (786,432) in src/lib/sparql/emit-test.f peak at their deepest nesting with one fresh 4,112-byte block live per level: a region whose block is lent takes a new block for each request (src/lib/sparql/region.f), so reusing freed memory (a5ddb133) cannot lower them. Acceptance: those two peaks fall; no heavy family's peak rises; every emit-test compile's SQL unchanged. Depends: a5ddb133. Claim: unassigned.
