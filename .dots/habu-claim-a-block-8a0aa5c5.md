---
title: Claim a block heap with no fixed count of heaps
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T15:53:54.543747+01:00"
---

Problem: src/core/block-heap.f:85 SLOTS fixes 65536 heap records; a full table throws E-MEM-MAP (:378) and CLAIM scans the table linearly (:366-380). AGENTS.md: no library fixes a count of workers, slots, connections or queued work. Each task that takes a block claims a record, and a growing SB (habu-replace-the-sb-3747ed41) makes every task that builds text one of them. Acceptance: a heap record is claimed in time independent of how many exist, with no fixed count of records; a released record is reused; spec/BlockHeap.tla models the claim and TLC checks it; test/heap-remote.f passes. Depends: none. Design: needed. Claim: unassigned.
