---
title: Spawn the engine under test in every test
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T01:10:35.479903+01:00"
---

Problem: src/lib/test/assert-test.f:103 and src/lib/test/spawn-report.f:101 spawn the literal relative path bin/hb, which CreateProcessW cannot start on Windows (no extension added); test/program-diagnostics-test.f, test/gate-dictionary-lib.f, test/wasm/harness.f:157, test/wasm/differential.f:105, test/wasm/hb-build.f:45, test/gate-stdlib-lib.f:49 and test/catch-stale-suite.f:240 do the same on the host. ENGINE-CANDIDATE:PATH$ names the engine under test (lane wcand moved six -test.f files onto it). Acceptance: every test spawn of the engine goes through ENGINE-CANDIDATE:PATH$; assert-test and a spawn-report user pass on pulsar via bin\\hb.exe --load; the touched suites pass on spark. Depends: none. Claim: unassigned.
