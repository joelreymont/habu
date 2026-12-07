---
title: Measure the largest pooled WITH-BYTES slot again
status: open
priority: 2
issue-type: task
created-at: "2026-11-10T23:10:38.692502+02:00"
---

Problem: POOL-MAX (src/lib/memory.f) is half the body size at which, on Linux arm64, zeroing a pooled WITH-BYTES slot cost as much as mapping one while SPAN:FILL stored a cell at a time; SPAN:FILL now runs the fill-bytes primitive, so that size is probably larger (inferred, not measured on arm64). Acceptance: an empty WITH-BYTES body timed pooled and mapped at sizes up to 64 KiB on Linux arm64, and POOL-MAX with its comment set from the size at which the two cost the same, or kept for a reason its comment states. Files: src/lib/memory.f. Verify: the timings; memory's own test. Depends: none. Claim: unassigned.
