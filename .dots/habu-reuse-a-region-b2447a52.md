---
title: "Reuse a region's large spare blocks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T02:35:10.126223+01:00"
---

Problem: src/lib/sparql/region.f TAKE-BLOCK makes a block of exactly the request's size when no spare holds it, so requests of CHUNK-BYTES or more that grow from one region to the next (a nest whose level k copies out k columns of 104 bytes) never reuse a spare: each strands a block, about 674 KB for k = 40..120. Acceptance: regions opened and ended in turn, each asking 104·k bytes for rising k, map a bounded total; every emit-test compile's SQL unchanged; no heavy family's peak rises. Depends: none. Claim: unassigned.
