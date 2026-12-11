---
title: "Keep a region block's record out of a block mapped alone"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:35:58.865019+01:00"
---

Problem: a region gives a request of CHUNK-BYTES or more a block of its own from the backing allocator, a 16-byte record then the payload (TAKE-BLOCK, src/lib/sparql/region.f:182); the arena maps a request of ALONE-FROM or more alone in whole 16 KiB granules and already keeps that block's record apart (ALONE, src/lib/arena.f:598). So every power-of-two request of 16 KiB or more maps one granule more than it asks: a 256-slot vector of 128-byte bindings, 32,768 bytes, maps 49,152, and an 8-byte binding field lowered emit-test.f's 'around values' accepted size from 18 to 14 (/tmp/carl-u3/g). Acceptance: a region's request of whole granules maps exactly those granules; 'around values' accepts 18 with that field; no emit-test.f accepted size falls; corpus SQL identical to master's; compile instructions on the profile cases rise by no more than 1 in 10,000. Depends: none. Claim: unassigned.
