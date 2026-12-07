---
title: Settle a tree whose spawn is half done
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T16:23:34.245401+01:00"
---

Problem: on Linux PROC-TREE's walk (src/lib/process-tree.f SETTLE) stops a child between its clone and its exec; its parent then waits in the kernel for that exec (state D, kernel_clone) for good, so no pass is quiet and the walk spends its whole CPU budget, seconds of wall time on a busy host, and prints a false cut-off line; every other walk in the process waits behind it. Shown with a raw clone(CLONE_VFORK); posix_spawn and Habu's own spawn use the same flag. Acceptance: a tree whose member waits for a stopped member's exec settles in the usual passes with no cut-off line, and a member that can still spawn is never taken as settled. Depends: none. Claim: unassigned.
