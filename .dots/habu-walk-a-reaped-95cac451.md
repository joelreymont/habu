---
title: Walk a reaped tree as its ancestor
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T01:46:55.577863+01:00"
---

Problem: src/lib/process-tree.f's reaper (KILL-PEERS) walks a tree it is not an ancestor of, so on Linux with Yama ptrace_scope=1 every /proc/<pid>/syscall read in SPAWNLESS? fails with EPERM; ASLEEP-FREEZE then takes each member in D with a stop pending as held, the walk overruns SETTLE-MS and is cut off, and a child made after the last listing escapes the kill (the child a signalled gate root left behind, 2026-12-11; the earlier cat survivor). Acceptance: the reaper reads every member's syscall on Linux (it is their ancestor, e.g. a child subreaper), a walk under load is not cut off for want of it, and a test shows a member spawned during the walk is killed; macOS keeps its walk. Depends: habu-keep-a-twice-e781e934. Claim: unassigned.
