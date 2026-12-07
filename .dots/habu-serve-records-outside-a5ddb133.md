---
title: Serve records outside a region from spare blocks
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T06:51:31.794678+01:00"
blocks:
  - habu-pack-a-region-d4f4fbbd
---

Problem: src/lib/sparql/region.f puts an ended region's blocks on the plan's spare list, which only a later region's TAKE-BLOCK reads; every record made outside a region (PLAN-REGION NULL: the plan's, the statement's texts, an outermost OPTIONAL's copied fields) comes from the syntax arena, so spares sit idle while the arena maps more: 150,512 bytes at opt-nested-bind k=81's peak under the OPTIONAL frame, 205,600 on exists-optional-filter at 1 MiB. A root region tried once raised 12 heavy peaks, by blocks that do not pack the arena's chunks (habu-pack-a-region-d4f4fbbd). Acceptance: a record made outside every region reuses a spare block; no heavy family's peak rises; opt-nested-bind and exists-optional-filter peaks fall; every emit-test compile's SQL unchanged. Depends: habu-pack-a-region-d4f4fbbd. Claim: unassigned.
