---
title: Remove object directories of replaced engines
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.488829+01:00"
---

Problem: src/lib/build-out.f and tools/hb-build-core.f:20 keep every engine's object directory; ~/Work/habu/.out/obj holds 39 (1.7 GB), ~/Work/zen/.out/obj 36 (1.9 GB). Acceptance: a build removes object directories unused for 7 days (settled limit); a stale directory goes, a fresh one stays. Depends: none. Claim: unassigned.
