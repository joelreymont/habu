---
title: "Reject a VEC:AT index past the vector's count"
status: open
priority: 2
issue-type: task
created-at: "2026-12-14T14:24:13.507730+01:00"
---

Problem: Maki's measurehunt (maki .jj-ws.noindex/tim/.out/lane/measurehunt-report.md): VEC:AT (src/lib/vector.f ~:120) answers data + i*width with no check against COUNT, so Maki's recognizer read index 0 of an empty table and got a stale 45 left by an earlier body; that value named a face 13 past the body's 32 trims and threw far from the cause, and a stale value in range would name a wrong face silently. Acceptance: VEC:AT rejects an index below 0 or at or past COUNT with a stated error naming the index and count; its cost measured on Habu's benchmarks and Maki's 14039 probe; an unchecked access kept only where a measured hot path needs it, named for being unchecked. Depends: none. Claim: unassigned.
