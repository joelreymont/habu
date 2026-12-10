---
title: "Keep a copied word's locals in registers"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:48:33.229114+01:00"
---

Problem: T0 gives a copy word's locals a frame in its caller: with `: AT-TOP ( ^arena n -- ^u8 ) {: a:^ bytes:n :} a ARENA-TOP @ {: at:n :} at bytes + a ARENA-TOP ! a at ADDRESS ;` (src/lib/arena.f) replayed in `: BUMP ( ^arena n -- ^u8 ) 2dup SPANLESS? if over ROOM over >= if AT-TOP exit then then PLACE ;`, BUMP's fast arm is 33 instructions with `sub sp`, `add sp` and `at` spilled to [sp,#16]; the stack form `over ARENA-TOP @ tuck + rot tuck ARENA-TOP ! swap ADDRESS` gives 29 and no frame. Acceptance: the locals form replays with no frame and no more instructions than the stack form, on every target. Depends: none. Claim: unassigned.
