---
title: Check a program that sets up a library
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T15:15:10.880800+01:00"
---

Problem: hb --check (the check stack, src/habu/check-run.f LOOSEN) stops with E-CHECK-STOPPED, status 1, at a library's setup step it does not run, before the program's own code: src/lib/pg.f ~1134 (`' NOTICE-LOG NOTICE-BODY !`, a store of a tick of an acting word) and src/lib/signal.f ~206 (REGISTER-RESET, a quotation registered with FORK-CHILD:REGISTER). So a correct program that requires pg.f stops (/tmp/jerry-pgchk/g.f: rc 1), as does one with a type error (p.f: rc 1, where the load gives 70), and hb --check checks none of Zen's or Tender's code, which replacing the source verifier (habu-check-src-through-1198f4ed) needs. Acceptance: hb --check of a program that requires pg.f and signal.f checks it to its end with the load's status (g.f 0, p.f 70, its rejection reported), keeping the stop rule's guarantee that status 0 means the load's; a test in test/check-run-test.f shows it. Depends: habu-stop-a-check-68f50c20. Claim: unassigned.
