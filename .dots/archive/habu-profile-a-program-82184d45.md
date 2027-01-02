---
title: Profile a program of any size
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T07:09:25.593662+01:00"
closed-at: "2027-01-02T07:26:59.965070+01:00"
---

Problem: src/habu/profiler.f's tables and its 18-bit record ids hold a fixed number of definitions, so prof-on rejects a larger program. Acceptance: a program of 200,000 definitions profiles, its tables sized from its count. Depends: the dictionary without a fixed number. Claim: unassigned.
