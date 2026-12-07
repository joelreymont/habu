---
title: "End a tree's members before its root"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:49:32.135671+01:00"
---

Problem: src/lib/process-tree.f END-TREE kills the root first, then the members in join order; a member's death sends SIGHUP and SIGCONT to each stopped group it orphans, so a member there that ignores SIGHUP runs until its own SIGKILL and a fork it completes in that window escapes the kill. Acceptance: END-TREE kills the members last joined first, then the root. Depends: none. Claim: unassigned.
