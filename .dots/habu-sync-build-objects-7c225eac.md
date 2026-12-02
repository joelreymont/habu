---
title: Sync build objects in groups
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.445288+01:00"
---

Problem: linker.f:2908 FS:REPLACE-CACHED per part reaches fs-mutate.f:1280 STAGED-SYNC, one fsync per object: 425 fsyncs, 1.3-1.7 s wall of a 6-7 s cold engine build; a C benchmark of write-all, fsync-all, rename-all takes 0.15 s against 1.45 s. Acceptance: objects synced in groups as FS:ATOMIC-CREATE-FILES does, each appearing only after its sync, flushed when the build ends or fails; cold engine wall measured before/after; warm==cold. Depends: none. Claim: unassigned.
