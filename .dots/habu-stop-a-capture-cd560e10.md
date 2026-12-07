---
title: "Detect leaks in PTT-NO-INHERIT by listing only"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T13:55:41.726579+01:00"
---

Problem: src/lib/process-task-test.f PTT-NO-INHERIT counts a capture that runs past its 3000 ms deadline (PTT-INHERIT-MS) as a descriptor leak, and PTT-LS-RUN compares the output of a listing its deadline killed against the baseline. A stall of the test process over 3 s therefore reads as a leak: the loaded suite failed assert 27 (expected 0 got 2) with no descriptor leaked, and a 4 s SIGSTOP reproduces it. Acceptance: the case finds a leak only from what a spawned child's descriptor listing shows, runs no capture against a wall deadline, and passes when the test process is stopped for seconds mid-case. Depends: none. Claim: unassigned.
