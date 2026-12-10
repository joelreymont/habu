---
title: Check vector and allocation sizes statically
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T04:48:04.061482+01:00"
---

Problem: VEC:MAKE runs CHECK-COUNT (vector.f ~:51) and ALLOC:BYTES its negative-length test (allocator.f ~:56) on every call by default, 25 and 8 of a small vector's 154 instructions (/home/joel/carl-briefs/zen-load/vecnew-report.txt), against AGENTS.md 'No runtime checks: check statically; bounds and other checks are generated on demand, never by default.' Acceptance: no size check runs by default; a negative or overflowing size is rejected statically where the count is known, and by a check generated only on demand otherwise; Tender's and Zen's suites pass. Depends: none.
