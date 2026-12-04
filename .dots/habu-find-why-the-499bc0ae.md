---
title: "Find why the suite's slowest rows take 9-11 minutes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T15:08:12.704740+01:00"
---

Problem: a full suite run (ocF5i, 2026-12-04) took 659 s for file-objects and 542 s for aot-shifted-bytes, against test/AGENTS.md's five-minute bound. Acceptance: the cause of each row's time measured (per-phase times, against an idle machine), and each row back under the bound or its cause fixed. Depends: none. Claim: unassigned.
