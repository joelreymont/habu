---
title: Cut a T0 slot store no load reads
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.900666+01:00"
---

Problem: src/habu/t0-place.f CUT-UNREAD cuts stores per slot, not per store: a slot read anywhere in the unit keeps every store to it, so a store overwritten before any load stays (x86-64 `mov [rsp+16],rsi` kept in a unit that replays `: LT2 {: a:^ bytes:n :} a @ {: at:n :} bytes at + a ! at ;` then `: LT1 {: a:^ bytes:n :} a @ {: at:n :} at bytes + a ! at ;`). Keeping a local's value in its vreg (habu-keep-a-copied-1e7fc32f) leaves that example's slot unread, so its stores go; what remains is a slot one load reads, whose other stores no load can. Acceptance: a store that no load can read is cut on every target; no load reads a cut store. Depends: habu-keep-a-copied-1e7fc32f. Claim: unassigned.
