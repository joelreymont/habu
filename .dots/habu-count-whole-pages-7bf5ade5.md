---
title: "Count whole pages in ARENA:PEAK on 64 KiB-page targets"
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T23:19:56.426080+01:00"
---

Problem: src/lib/arena.f maps chunks of 16 and 32 KiB (GRANULE), but Wasm's map-anon grows memory in 64 KiB pages (src/arch/wasm/link-routines.f) and arm64 Linux may boot with 64 KiB pages (src/habu/stack-abi.f PAGE-BYTES): there each chunk costs a whole page, so ARENA:PEAK counts less than is mapped and a small arena maps up to four times its chunks. Acceptance: on every target ARENA:PEAK is at least the bytes its mappings take, and no chunk is smaller than the target's page. Depends: none.
