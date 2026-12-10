---
title: "Take off a cut's records by when they were made"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T02:55:50.894778+01:00"
---

Problem: src/lib/arena.f RESTORE stops at the first record born below the mark, so an action run by CUT n that takes from a span and then CUTs to a later mark x leaves the records born at x linked over bytes CHOP frees; master's engine fails the reviewer's reproducer (afixrv2 F0). Acceptance: after a CUT to a mark, kept links no record made after that mark and the lists are as at that mark whatever floor an action moved the arena to; arena-test.f has the reproducer as a test that fails before and passes after. Depends: none. Claim: unassigned.
