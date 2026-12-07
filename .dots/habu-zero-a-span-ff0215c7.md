---
title: Zero a span without a SPREAD per cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:49:36.643597+01:00"
---

Problem: SPAN:FILL (src/lib/span.f:90-96) stores one cell at a time and recomputes SPREAD for every cell; ARENA:CHOP zeroes about 501 KB per SPARQL compile through it (dot 08a91d3d's hunt: SPAN:FILL from CHOP and ENDING 1.2% of a compile's profile samples). Acceptance: a fill of n bytes does work proportional to n with no per-cell recomputation, measured on the same profile; every caller's bytes unchanged. Depends: none. Claim: unassigned.
