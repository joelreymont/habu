---
title: A timed TCP wait answered late in the suite
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T03:23:46.496908+01:00"
---

Problem: src/lib/net/tcp4-test.f T-WAIT-DATA (:668-689) asserts that a READABLE-WITHIN? wait answers within WAIT-MS (500) of a peer task that writes after 50 ms; in a full suite run on spark (test/run.f, 350 tests, load average about 21 on 20 CPUs, under a 16G memory limit) it took 500 ms or more, while three runs of the file alone passed. The cause of the late answer is not known. Acceptance: the cause named with evidence (where the 450 ms went), and fixed at its layer so the case's bound holds in a full suite run. Depends: none. Claim: unassigned.
