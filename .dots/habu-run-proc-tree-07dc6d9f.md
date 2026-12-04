---
title: "Run PROC-TREE:CPU-NS-EACH on a Mac"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T17:18:53.675620+01:00"
---

Problem: CPU-NS-EACH (src/lib/process-tree.f) reads many trees' CPU from one process-table pass; its macOS path is type-checked by the build but never run, and assumes proc_pidinfo PROC_PIDT_SHORTBSDINFO answers for other users' processes; if that is rejected, the gate pool's heartbeat throws on macOS. Acceptance: on a Mac, CPU-NS-EACH over a tree of busy loops answers what CPU-NS answers for each root, and a process of another user does not make it throw. Depends: the gate pool stack landing. Claim: unassigned.
