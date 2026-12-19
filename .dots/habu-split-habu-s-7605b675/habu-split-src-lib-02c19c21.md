---
title: Split src/lib/error-test.f into one file per package
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:51.356522+01:00"
closed-at: "2026-12-20T00:43:40.285612+01:00"
close-reason: "src/lib/error-test.f's second package PB is a part of ERROR-TEST, so the file opens one package and its LISTED line went"
---

Problem: src/lib/error-test.f defines 2 packages. Acceptance: one file per package, each package's words and their callers unchanged, no behaviour change (the suite passes before and after), its entry leaves the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
