---
title: "End a tree kill's walk by its state, not the clock"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.425218+01:00"
---

Problem: PROCESS:KILL-TREE's walk (src/lib/process-tree.f SETTLE, :447-451) is cut off once the wall clock passes SETTLE-MS (2000 ms, :70), so a host that runs it late cuts off a walk that would have settled, and src/lib/process-tree-test.f:318 RESUME-WALK-IN (`text CUT-OFFS 0 T=`) fails without a defect; KILL-TREE answers nothing that says whether its walk settled. Acceptance: whether a walk settled does not depend on how late the host ran it, KILL-TREE's caller can tell a settled walk from a cut-off one, and process-tree-test passes while stopped for seconds mid-case. Depends: none. Claim: unassigned.
