---
title: "Split Habu's source files over 2,000 lines"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:15:44.571337+01:00"
---

Problem: the files the size test (dot habu-fail-the-suite-44983c28) lists as still to split. Acceptance: each child's file is split into modules of at most 2,000 lines by subject (one package or concern per file), no behaviour change (the suite passes before and after; callers' require lines move with it), and its entry leaves the size test's list; biggest first. Depends: habu-fail-the-suite-44983c28. Claim: unassigned.
