---
title: Undo a rolled-back does> patch in the checker and the engine alike
status: open
priority: 2
issue-type: task
created-at: "2026-11-03T16:49:56.735591+02:00"
---

Problem: a does> patch to a word made before a failed `evaluate` survives the rollback. With `require src/lib/test/eval.f`, `: X ( -- ) ; : QQ:X ( -- ) create 0 , does> ( -- n n ) @ dup ; variable PV s" : PD ( -- ) X does> ( -- n ) drop 9 ; PD -77 throw" TEST-EVAL:RC . PV .` prints -77 and then 9: PD is gone, but PV is no longer a variable and runs PD's clause, whose code the failed text compiled. Engine and checker agree on PV's new type, so nothing is rejected. The only known way in is the false definer mark habu-make-the-does-dd17900b describes; without it a does> in a word that creates nothing is E-DOES-UNCREATED. Acceptance: after a failed `evaluate` every word made before it has the code and the type it had, on arm64 and x86-64, by the frame's rollback restoring both, or by a patch to a record older than the definer's own `create` being impossible in the engine, not only rejected by the checker; test/certify-does-definer.f holds the program, with PV still a variable that stores and fetches after it. Depends: habu-make-the-does-dd17900b. Claim: unassigned.
