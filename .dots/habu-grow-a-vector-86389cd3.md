---
title: Grow a vector without touching its room
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T08:02:39.291122+01:00"
---

Problem: a VEC:vector grows by ALLOC:RESIZE; on Linux heap.f RESIZE-BYTES (src/lib/heap.f:26-33) reallocs (mremap, no copy, for a large block) then zero-fills the whole grown tail (:32), keeping vector.f's rule that bytes past COUNT are zero, so every page of the new room becomes resident: a 33 MiB request body holds 65 MB resident just past a doubling (1.93x; jb-growbody lane 2026-12-24). On Wasm and Windows RESIZE-BYTES (:45-51) allocates anew and copies, so old and new storage stand together there. Acceptance: a vector just past a doubling holds resident about what it counts, on every target; old and new storage never stand together for a large block on any target. Depends: none. Claim: unassigned.
