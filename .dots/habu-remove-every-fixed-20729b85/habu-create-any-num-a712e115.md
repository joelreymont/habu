---
title: Create any number of files without a fixed group
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T02:46:43.272109+01:00"
blocks:
  - habu-sync-build-objects-7c225eac
---

Problem: src/lib/fs-mutate.f:841 fixes ATOMIC-GROUP at 64: FS:ATOMIC-CREATE-FILES fills, syncs and publishes at most 64 files at a time, a count Habu set itself (AGENTS.md Changes, Joel 2026-12-04: no caps, slots or workers). Its reason, descriptors bounded and shared with a server's sockets, is what the system's open-file limit already bounds (dot 57a64ace raised the soft limit to the hard one). Acceptance: FS:ATOMIC-CREATE-FILES has no fixed count of files in flight; files it cannot open at once for want of descriptors still all land, each the whole file or absent after a crash. Depends: habu-sync-build-objects-7c225eac (its design decides how a build's files are synced in groups). Claim: unassigned.
