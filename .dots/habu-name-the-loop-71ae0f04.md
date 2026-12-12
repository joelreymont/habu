---
title: "Name the loop's start type at a back edge"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T02:52:45.184251+01:00"
---

Problem: at a loop's back edge a hand rejection's head says 'the type this quotation is passed as' (master, e.g. d7/q00018 in the 9351 checker programs), where the type it means is the one the loop started with. Acceptance: the head and label name the loop's start type at a back edge; a test in test/diag-position-test.f; every verdict unchanged on the 9351 programs. Depends: none.
