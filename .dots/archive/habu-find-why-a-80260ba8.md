---
title: Find why a Windows build of json-read-test crashes the checker
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:17:30.247208+01:00"
closed-at: "2026-12-19T23:12:38.971404+01:00"
close-reason: "PROBE (src/core/check-walk.f) hands a build copy's probe to the checker that owns the source through CHECKER-OWNER-ABI:PROBE-OFF, which hb's checker fills with OWNED-PROBE (test/build-probe-owner.f); a wrapper requiring src/lib/json-read-test.f stops E-TARGET-WORD at its top-level JSON-TEST:RUN for windows-x86-64 (VIRTUAL-ALLOC) as for linux-x86-64 (JRT-GET-AFFINITY)"
---

Problem: hb-build --target windows-x86-64 of a wrapper requiring src/lib/json-read-test.f kills the checker with the internal error 'checker: facts text outside DATA' (EXIT-STATUS:INTERNAL) when the build reaches the top-level JSON-TEST:RUN at :2568; the Linux target gives the normal E-TARGET-WORD there (stuart's host-threads hunt, 2026-12-19, at master 10ad94c6). Acceptance: the cause found and fixed in the checker, the Windows build giving the same diagnostic as Linux, with a test.

Cause (stuart-jsoncrash hunt, 2026-12-19, at master 10ad94c6): not Windows-specific. Every program build compiles the startup files, checker.f and check-walk.f among them, and the build's compiled copy of CHECK-CANDIDATE! / CHECK-QUIET-CANDIDATE! runs at build time against hb's dictionary and data-base cells but with its own unopened state (BUILD-FIRST, HB-CEILING, stores, link table): PROBE check-walk.f:2393 -> CHECK-QUIET-TEXT! :2443 -> READ-BOUND :4640 -> READ-IX :4593 -> FACTS@ checker.f:4448, whose :4453 test reads hb's record 37 (`dup`) against IMAGE-BASE instead of hb's data-base, so the length cell is garbage (die at :4462, 'facts text outside DATA') or zero (false E-BAD-STORED-SIGNATURE at check-walk.f:4549); the skip for hb's own records at :4645 never fires for the same reason. Reproducers /tmp/stuart-probefix/min/r1.f (false E-BAD-STORED-SIGNATURE on windows-x86-64 and linux-x86-64) and r4.f (INTERNAL die on windows-x86-64, linux-x86-64 and native linux-aarch64). The BUILD-FIRST/IMAGE-BASE split came with dcd00f50 (2026-11-10). Behind it on Windows json-read-test's build-time RUN reaches VIRTUAL-ALLOC (E-TARGET-WORD), an artifact of building a test that runs at load.

Settled (stuart, 2026-12-19, long-term rule): PROBE hands the probe to the checker that owns the source (SOURCE-OWNER-A @ DECLARATIONS <>) through a new checker-owner ABI slot at the owner record's end, CHECKER-OWNER-ABI:PROBE-OFF, taking the probe's kind (CHECK!, candidate, quiet), registered by hb's checker beside its other CHECKER-REG owner registrations in check-walk.f. A `target` section around the three probes is rejected: native builds would still crash.
