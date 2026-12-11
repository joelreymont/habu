---
title: Walk x86-64 callers exactly under --memory-profile
status: closed
priority: 2
issue-type: task
created-at: "2026-12-11T08:30:30.633266+01:00"
closed-at: "2026-12-11T10:43:06.085311+01:00"
---

Problem: on x86-64 the memory profiler finds callers by scanning the stack for cells that look like return addresses (src/habu/memory-profiler.f), so stale ones become callers and owners: test/memory-profile.f's KEEP-HEAP 500 bytes are named MEMORY-PROFILE-TAKES:MAP-C on pulsar, while arm64 walks frame records exactly. Acceptance: x86-64 caller chains are exact (frames the walker can follow, as arm64's records), shown by the memory suite's owner checks passing on pulsar with the same owners as on arm64. Depends: none. Claim: unassigned.
