---
title: Spawn the engine under test in every test
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:10:35.479903+01:00"
---

Problem: test/program-diagnostics-test.f :301, :329, :350 and :369 start the literal bin/hb through `/bin/sh -c`, and test/gate-stdlib-lib.f:49 PRODUCT-SPAWN$ (test/run.f's own spawn of a row) names the literal relative path bin/hb, which CreateProcessW cannot start on Windows (no extension added). ENGINE-CANDIDATE:PATH$ names the engine under test, which every other test spawn now uses. Acceptance: every test spawn of the engine goes through ENGINE-CANDIDATE:PATH$ without a shell; assert-test passes on pulsar via bin\\hb.exe --load; the touched suites pass on spark. Depends: habu-run-habu-s-64d9d7f1 (runner.f's fcntl, for the pulsar pass). Claim: unassigned.
