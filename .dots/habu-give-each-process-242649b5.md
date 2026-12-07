---
title: Give each process-tree walk its own storage
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:51:19.386372+01:00"
---

Problem: src/lib/process-tree.f keeps its scratch (STAT, CUR, TASK-DIR, the member table and listings) process-wide behind the WALKING lock, so walks, readings (RUNS?, CATCHES?) and GROUP-LIVE? in one engine take turns, and a walk can hold the lock for seconds (process-tree.f:623). Once chrome.f's CLOSE asks GROUP-LIVE?, it waits in WALK-GET behind any walk, and GROUP-MS does not bound that wait. AGENTS.md: no library fixes a count of workers, slots, connections or queued work. Acceptance: each walk or reading owns the storage it uses and releases it when it ends, so none waits for another; WALKING is gone; a test runs a walk and a reading at once in one engine. Depends: none. Claim: unassigned.
