---
title: "Classify the allocator's size checks"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:28:09.493357+01:00"
---

Problem: src/lib/allocator.f BYTES (:56) and RESIZE (:70) throw on a negative size and src/lib/vector.f CHECK-COUNT (:50-54) on a count past capacity, at run time in default code; none is classified as catching a program error or guarding outside data. Zen's src/document/word-structure.f:4452-4453 says it relies on E-VEC-CAPACITY. Acceptance: each is a static check, a check of outside data where it enters, or code instrumented on demand; Zen's reliance traced to its call path and kept working. Depends: none. Claim: unassigned.
