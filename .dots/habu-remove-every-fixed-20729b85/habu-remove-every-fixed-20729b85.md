---
title: "Remove every fixed count from Habu's libraries"
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T14:49:38.962219+01:00"
---

Problem: libraries fix counts of workers, slots, connections and queued work (HTTP:MAX-WORKERS, PG:CONFIGURE, MODEL's 64 windows, GENIO's 8 devices, 16 PTY children, QUEUE, 12 check lanes, Windows' 64-handle waits, the test pool's limit and 1024 test items). AGENTS.md Changes (Joel, 2026-12-04): no library fixes such a count; work runs on a task of its own and gives back what it takes; a machine that coordinates tasks or processes has a TLA+ spec in spec/ that TLC checks. Joel 2026-12-22: "remove this limit, we don't need it! look for other caps and remove them if we don't need them. ask me if in doubt". A census of every remaining fixed limit in src/ and tools/ (counts, sizes, lengths, depths, fixed buffers) finds each cap and whether anything needs it; each unneeded one becomes a child here, each doubtful one goes to Joel. Acceptance: every child closed. Depends: children. Claim: agent=jerry (census running).
