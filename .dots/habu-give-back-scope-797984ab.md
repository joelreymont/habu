---
title: Give back scope chunks, then pool to 64 KiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:40:25.602631+01:00"
---

Problem: WB-LEAVE (src/lib/memory.f) never unmaps a chunk it empties, so a thread keeps what its deepest nest mapped until it ends; for that reason alone POOL-MAX stays at a 5,888-byte body, and a larger one is mapped and unmapped at each call, which costs 2.6 us against 0.7 at 16 KiB and 5.3 against 2.6 at 64 KiB (neubau, idle). Acceptance: after a nest unwinds, its thread keeps at most one emptied chunk beside the first, and a loop across a chunk's end maps nothing after its first pass; bodies up to 64 KiB are pooled; memory's tests pass. Depends: habu-zero-a-span-ff0215c7.
