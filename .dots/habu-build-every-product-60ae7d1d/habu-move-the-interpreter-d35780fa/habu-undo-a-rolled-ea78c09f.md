---
title: Undo a rolled-back does> patch in the checker and the engine alike
status: closed
priority: 2
issue-type: task
created-at: "2026-11-03T16:49:56.735591+02:00"
closed-at: "2026-12-08T10:02:41.365807+01:00"
close-reason: no one shown to meet it
---

Problem: the rollback after a failed `evaluate` restores no word's code that a does> in the failed text patched; only the checker keeps a does> from patching a word made before it. With `require src/lib/test/eval.f`, `: X ( -- ) ; : QQ:X ( -- ) create 0 , does> ( -- n n ) @ dup ; variable PV s" : PD ( -- ) X does> ( -- n ) drop 9 ; PD -77 throw" TEST-EVAL:RC .` is rejected (a does> in a word that creates nothing); a checker path that let it through would leave PV running PD's clause, whose code the failed text compiled. Acceptance: after a failed `evaluate` every word made before it has the code and the type it had, on arm64 and x86-64, by the frame's rollback restoring both, or by a patch to a record older than the definer's own `create` being impossible in the engine, not only rejected by the checker; test/certify-does-definer.f holds the program, with PV still a variable that stores and fetches after it. Depends: none. Claim: unassigned.
