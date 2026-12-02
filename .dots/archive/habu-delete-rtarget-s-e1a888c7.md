---
title: "Delete RTARGET's uncalled words"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T13:48:38.307585+01:00"
closed-at: "2026-12-02T13:51:31.110342+01:00"
---

Problem: src/compiler/target RTARGET words with no caller outside tests: EMITTER, EMITTER-WITH, NO-EMITTERS, PRODUCT, DEFAULT, FOR-COMPILER, FOR-OUTPUT, BUILD-IDENTITY, SAME-BUILD-IDENTITY?, LINK-COMPATIBLE?, RUNTIME-ADMISSIBLE?, EXECUTABLE-HERE?, WITH-FEATURES; none at all: EXECUTION-TARGET, FEATURES@, EXECUTION@; the foreign-abi, runtime and habu-abi enums serve only them; docs/xcomp.md:10-53 describes them. tools/build-target.f is reached only by test/compiler/target-resolve.f. Acceptance: after a census of every repo that loads Habu, the uncalled words, the enums only they use, build-target.f and the tests that only exercise them are gone and xcomp.md no longer describes them. Depends: none. Claim: unassigned.
