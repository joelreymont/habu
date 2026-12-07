---
title: "Scan less of /proc to end a test's tree"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:12:07.153317+01:00"
---

Problem: each pass of PROC-TREE's walk (src/lib/process-tree.f SCAN-LINUX) reads the stat file of every process on the host to find the members of one tree, and a walk takes at least two passes; a test run ends many trees at once, one walk per reaper, so ending them costs the host's process count times the number of trees, and a signalled run of 40 tests took 8 to 19 s to end on a busy host. A CPU reading (CPU-NS-EACH, once a beat in test/gate-pool.f) lists the host once but reads every listed process again on each pass that finds a child. Acceptance: ending a tree reads only its own processes where the host can name them (a process's children and its group's members), with the same members found as today, shown by the number of files a walk opens on a host with thousands of processes and the same for a CPU reading; ending 40 trees at once no longer grows with the host's process count. Depends: habu-settle-a-tree-3c75ab86. Claim: unassigned.
