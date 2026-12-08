---
title: Let discovery follow a word that reuses a loader name
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T08:03:01.728539+01:00"
---

Problem: `package KEVP : REQUIRED ( n str str -- n ) 2drop ; : USE ( -- n ) 5 s" a" s" b" REQUIRED ; ;package` loads, but tools/check.f rejects it E-LOADER-FORM ("loader word used after the file defined its name"): tools/source-discovery.f SD-SHADOW marks the loader names a file defines and SD-CHECK-USE stops at any later use, though name resolution gives the package its own word. Nine Tender files (tenderd/platforms/tetratech.f:112 REQUIRED, test/tenderd/comparing-test.f:94) verify nothing. A file that reopens such a package elsewhere is read as a load today. Acceptance: discovery reads a loader-named token as the program's word wherever name resolution finds the program's definition (its package open, in this file or a reopening one) and as the loader elsewhere; the program above verifies; Tender's tetratech.f verifies; tools/source-discovery-test.f keeps a stop only where the token is the loader. Depends: none. Claim: unassigned.
