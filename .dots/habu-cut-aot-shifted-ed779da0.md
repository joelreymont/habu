---
title: "Cut aot-shifted-bytes' copied helper and weak subject"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T17:44:29.273929+01:00"
---

Problem: test/aot-shifted-bytes.f defines its own EXPECT-OUT-LACKS, a copy of GE-EXPECT-OUT-LACKS in test/gate-common-lib.f; and its semaphore subject (SEMAPHORE-LIB$, SEMAPHORE-SHOW in SHIFTED-CASE) caught none of three linker mutants on Linux, only a guard cell relocated as an address, so it may not carry its weight. Acceptance: the file uses the shared helper; the semaphore subject is cut if every mutant it catches is caught by another test, else kept with that mutant named beside it. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/aot-cut.
