---
title: "Keep an exported definer's parse facts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:00:47.121654+01:00"
---

Problem: check.f --verify-only stops with W-CHECK-STOPPED at a call of a does> definer reached through EXPORT, and checks nothing after it: package PI, : MK ( n -- ) create , does> ( -- n ) @ ;, public, EXPORT MK, ;package, then 7 PI:MK Z at top level. A load runs it, and the same definer declared public checks with rc 0, so the alias loses the fact that says what the definer reads. Acceptance: check.f checks the exported form as it checks the public one, to the end of the file. Depends: none. Claim: unassigned.
