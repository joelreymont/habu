---
title: Split src/lib/ffi-abi-test.f into one file per package
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:51.331192+01:00"
closed-at: "2026-12-20T00:43:40.324204+01:00"
close-reason: "src/lib/ffi-abi-test.f's second package SHADOW is a part of FFI-ABI-TEST, so the file opens one package and its LISTED line went"
---

Problem: src/lib/ffi-abi-test.f defines 2 packages. Acceptance: one file per package, each package's words and their callers unchanged, no behaviour change (the suite passes before and after), its entry leaves the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
