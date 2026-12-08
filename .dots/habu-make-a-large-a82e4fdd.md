---
title: "Make a large arena request's placement not move the peak"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:38:27.475323+01:00"
---

Problem: src/lib/arena.f BUMP (:307-316) puts a request of ALONE-FROM or more in the newest chunk when its tail holds it, else maps it alone, so how many chunks a compile maps depends on how much the chain held before: in emit-test.f's exists k=169 a 24 KiB vector resize lands in the chain where it once was mapped alone, and a later 4 KiB block then maps a 64 KiB chunk (+32 KiB). Acceptance: a compile's peak does not depend on whether a large request found room in the chain; exists 169's peak no higher than master's at bc1a7dd7; statements unchanged. Depends: none.
