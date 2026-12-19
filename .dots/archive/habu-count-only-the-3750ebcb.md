---
title: "Count only the parked task's thread on Windows"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:39:40.483046+01:00"
closed-at: "2026-12-19T22:46:44.784711+01:00"
close-reason: T-PARKED-THREADS snapshots after OPEN-PAIR and asserts one new thread id; case 12 passes on Linux and PULSAR
---

tcp4-test case 12 (T-PARKED-THREADS, src/lib/net/tcp4-test.f:545-559) compares the whole process's thread count against BASE-THREADS, read in RUN (:1026) before Winsock loads; on Windows loading mswsock.dll starts 2-3 OS thread-pool (loader) workers, so the case got 5 for 2 (stuart-tcp4win hunt on PULSAR, 2026-12-19, probes in /tmp/stuart-tcp4case/probe). Settled: take TEST-HOST:SNAPSHOT right after OPEN-PAIR and assert TEST-HOST:NEW-THREADS 1, delete BASE-THREADS (:69-70, :271, :1026), and say in the comment why the snapshot follows OPEN-PAIR. Acceptance: case 12 passes on PULSAR and Linux.
