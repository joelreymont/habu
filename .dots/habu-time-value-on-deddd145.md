---
title: Time VALUE= on one kind of core
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:35:14.827124+01:00"
---

Problem: src/lib/json-read-test.f JRT-EQ-LEASTS (about 1009) takes the least of five thread-CPU timings of each pair, but the least t4 and the least t8 can come from different core kinds. On spark (10 Cortex-X925, 10 Cortex-A725) the 4000-deep pair takes 3.02 ms on an X925 and 5.73 ms on an A725, the 8000-deep 6.21 and 11.6 ms: t8/t4 is 2.03 on one kind and 3.85 across kinds, past the bound of 3, so JRT-TEST-VALUE-EQ-DEPTH-TIME failed once in a full suite under load. JRT-TEST-VALUE-EQ-MEMBERS-TIME measures the same way. Acceptance: neither time test can fail from where the scheduler places the thread on a machine with mixed cores; both still fail on a walk that rereads each enclosing object or rescans per key. Depends: none. Claim: unassigned.
