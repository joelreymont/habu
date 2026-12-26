---
title: Grow a vector without touching its room
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T08:02:39.291122+01:00"
---

Problem: a VEC:vector grows by ALLOC:RESIZE. On macOS heap.f RESIZE-BYTES (src/lib/heap.f:104-111) reallocs then zero-fills the whole grown tail (ZERO-GROWN, :98-99), keeping vector.f's rule that bytes past COUNT are zero, so every page of the new room becomes resident. On Wasm and Windows RESIZE-BYTES (:123-129) allocates anew and copies, so old and new storage stand together there. Acceptance: a vector just past a doubling holds resident about what it counts, on every target; old and new storage never stand together for a large block on any target. Depends: none. Claim: unassigned.
