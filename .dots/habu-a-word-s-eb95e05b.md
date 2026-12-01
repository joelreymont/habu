---
title: "A word's locals are stored to a frame never read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T06:34:38.376390+01:00"
---

Problem: T0 on linux-aarch64 stores each {: :} local to the machine stack and then works from registers only (ELEMENT, src/core/dynamic-storage.f), so the stores are dead. Acceptance: a local's frame store is emitted only where the frame copy is read, on every target; engine fixpoint holds. Depends: none.
