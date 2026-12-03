---
title: Make an empty byte vector in an allocator
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T16:53:39.695731+01:00"
---

Problem: 410 sites (and kai's private TEXT) spell an empty byte vector as 0 [type] u8 VEC:NEW. Acceptance: VEC:NEW-BYTES ( ^ALLOC:allocator -- ^VEC:vector<u8> ) (name: Joel 2026-12-03) in src/lib/vector.f; kai can drop its TEXT. Depends: none. Claim: unassigned.
