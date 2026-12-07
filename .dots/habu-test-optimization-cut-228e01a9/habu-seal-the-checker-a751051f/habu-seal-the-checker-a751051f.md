---
title: Seal the checker-owner entries from checked source
status: open
priority: 2
issue-type: task
created-at: "2026-10-04T02:34:47.723513+03:00"
---

Problem: a program can call words that only the engine should. After `require src/compiler/native/checker-owner.f` its public words resolve: BIND-REGIME! (:21), DOES-CHECK (:24), DOES-REPORT (:29), WRITE-WINDOW (:34), CALL-CELLS (:39) and MATCH-PAYLOAD (:42). `: W ( -- ) 70 CHECKER-OWNER:WRITE-WINDOW ; W : X ( n -- n ) 1 + ;` certifies, shuts the checker's write window and ends the load with status 70 and no message. CHECK:MULTI-ERR-BEGIN and CHECK:MULTI-ERR-END, which the tests use, are also callable from any program. The checker's stores are protected only if no such entry, field of the checker's owner record or defer is reachable. Decision (Joel): package privacy and nested packages do this, with no third section, owner mark or caller check; COMP is the compiler, XCOMP the builder of an image for a target and CHECKER the checker; their parts keep their names, and a part's public words exist only inside its parent. Acceptance: no engine-only checker entry, owner-record field or defer can be named, ticked, executed or rebound by a program, whether or not it requires an engine source file; a test holds the rejection of each word above; the engine's own callers and the multi-error tests still work. Depends: none. Claim: unassigned.
