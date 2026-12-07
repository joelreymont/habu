---
title: "Pack a region's blocks into the arena's chunks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T06:28:25.481204+01:00"
blocks:
  - habu-reuse-a-region-b2447a52
---

Problem: src/lib/sparql/region.f TAKE-BLOCK makes a block of CHUNK-BYTES payload plus its record, a size that does not divide the backing arena's chunks, so each chunk ends in a tail no block fits. A variant whose blocks took 4080 bytes, 16 to a 64 KiB chunk (measured with the plan's texts in a region of their own), lowered 34 heavy families' peaks by 2,179,072 bytes in all and raised 12. Acceptance: region blocks pack the arena's chunks; no heavy family's peak rises; every emit-test compile's SQL unchanged. Depends: habu-reuse-a-region-b2447a52. Claim: unassigned.
