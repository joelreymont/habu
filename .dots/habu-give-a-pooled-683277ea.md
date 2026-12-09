---
title: "Give a pooled task's region pages back when it ends"
status: active
priority: 2
issue-type: task
created-at: "2026-12-09T11:22:40.663860+01:00"
---

Problem: TASK-RELEASE-MEM (src/lib/task.f:966) keeps a pooled task's region mapped and REGION-CLEAR (:900-902) zeroes it by writing every byte, so each record's region stays resident for the process's peak count of tasks: 1.76 GB at 9,459 tasks in a test peer (Zen hunt-peer, 2026-12-09). Acceptance: a pooled task's region pages are given back to the OS when it ends and read as zero when reused, on Linux and macOS, measured by RSS after a peak of tasks ends; task tests pass. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/habu-region.
