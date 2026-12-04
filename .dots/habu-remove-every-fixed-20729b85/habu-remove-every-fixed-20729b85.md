---
title: "Remove every fixed count from Habu's libraries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T14:49:38.962219+01:00"
---

Problem: libraries fix counts of workers, slots, connections and queued work (HTTP:MAX-WORKERS, PG:CONFIGURE, MODEL's 64 windows, GENIO's 8 devices, 16 PTY children, QUEUE, 12 check lanes, Windows' 64-handle waits, the test pool's limit and 1024 test items). AGENTS.md Changes (Joel, 2026-12-04): no library fixes such a count; work runs on a task of its own and gives back what it takes; a machine that coordinates tasks or processes has a TLA+ spec in spec/ that TLC checks. Acceptance: every child closed. Depends: children. Claim: unassigned.
