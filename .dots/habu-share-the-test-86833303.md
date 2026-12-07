---
title: Share the test word that pins a thread to one CPU
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:30:03.452018+01:00"
---

Problem: src/lib/task-test.f ON-ONE-CPU and src/lib/json-read-test.f JRT-PIN and JRT-UNPIN each declare sched_getcpu, sched_getaffinity and sched_setaffinity and build a one-CPU mask, two copies of one mechanism. Acceptance: one word runs an xt on the calling thread's CPU and restores its mask, in a test support file both tests load, failing with the call and errno where a call fails; both tests pass. Depends: none.
