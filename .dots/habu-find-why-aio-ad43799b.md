---
title: Find why AIO readiness lands late on Linux
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T18:51:42.321346+01:00"
---

Problem: the socket-reuse probe (/tmp/jerry-kai/wreuse/probes/reuse.f, linux-aarch64, five runs) saw task B's POLL readable end 9 ms and 44 ms after the byte landed in the a-first case and 9 ms in two-tickets, where the other runs end within 1 ms; nothing explains the delay. Acceptance: the cause is named with evidence and fixed, and B's ticket ends within 1 ms of the byte in 20 runs of each case. Depends: none. Claim: unassigned.
