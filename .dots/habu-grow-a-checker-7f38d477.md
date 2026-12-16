---
title: Grow a checker arena without holding two copies
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T20:07:05.227769+01:00"
---

Problem: ARENA-BYTES-GROW (src/core/arena-alloc.f) maps fresh pages, copies and then abandons the old mapping, so at each growth the process holds both; the effect store's last doubling sets the Zen load's peak RSS, which rose 0.48 MB in a candidate whose store grew later (master 5bccec8b, /tmp/jb-sigonce). Acceptance: an arena grows without a second copy held on every target (or a stated reason a target differs); the Zen load's peak RSS no higher, instructions no higher; exact (the 9351 programs identical); warm = cold. Depends: none.
