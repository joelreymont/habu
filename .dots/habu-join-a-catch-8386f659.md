---
title: Join a catch cell met with a var pushed before the literal
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:00:25.551678+01:00"
---

Problem: a reshaping catch leaves stale a cell whose thrown value is an untyped variable's address pushed in the same definition before the literal: with error.f, option.f, `variable CS-TICK  variable CS-TICK2`, `: N8 ( -- n ) 1 2 CS-TICK2 [: CS-TICK @ 0= if 7 throw then drop drop drop 5 OPTION:SOME CS-TICK ;] catch drop @ nip ;` is rejected E-STALE-READ at @ (installed rejects it too), while the same with the address passed in as an input (`( n n ^n -- n )`) loads. Cause unknown: the per-cell meet of CS-TICK2's pointee var (older than the literal) with the body's CS-TICK pointee var changes the older var. Acceptance: N8 loads and reads each path's own cell; B26 and B27 in test/catch-stale-suite.f stay rejected; catch-stale passes. Depends: none. Claim: unassigned.
