---
title: "The return seal's reason names a read when no token read"
status: open
priority: 3
issue-type: task
created-at: "2026-11-10T20:58:08.773647+02:00"
---

Problem: a body whose return base was bound by a call is told that it read below its own cells, though nothing reads: `: U1 ( U | U -- U | U ) ;  : B ( n -- n ) U1 ;` is E-RETURN-STACK "this reads below the return-stack cells pushed here", with the help to read only cells pushed with >r. `: B ( -- ) [: 5 U1 drop ;] drop ;` says the same, placed at `;]`, not at U1. The records come from CHECK-NO-BORROW (src/core/checker.f:23420) and QUOT-RSEAL (:23434), their texts from src/core/render.f:1950 and :2393. Rejecting a signature such as U1's where it is written removes these two programs. Acceptance: once that rejection is in, either no program reaches the two seals with a base bound by a call, shown by a proof, and the branches are deleted, or one that does gets a reason and help naming the call, placed at the call, in a body and in a literal; a real read keeps today's text; CASE-RETURN-BOUND (test/top-row-storage-test.f:362) tests what remains. Depends: habu-a-signature-may-7ac7f503. Claim: unassigned.
