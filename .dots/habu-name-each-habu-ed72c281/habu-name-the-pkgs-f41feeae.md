---
title: Name the packages of tools/unicode after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.558147+01:00"
closed-at: "2026-12-11T00:19:21.268432+01:00"
---

Problem: 21 files in tools/unicode define a package not named after the file, or none: tools/unicode/case-generate.f tools/unicode/case-verify.f tools/unicode/class-generate.f tools/unicode/class-parse.f tools/unicode/class-verify.f tools/unicode/compose-generate.f tools/unicode/compose-verify.f tools/unicode/decompose-generate.f tools/unicode/decompose-verify.f tools/unicode/script-generate.f tools/unicode/script-verify.f tools/unicode/case-generate-main.f tools/unicode/case-verify-main.f tools/unicode/class-generate-main.f tools/unicode/class-verify-main.f tools/unicode/compose-generate-main.f tools/unicode/compose-verify-main.f tools/unicode/decompose-generate-main.f tools/unicode/decompose-verify-main.f tools/unicode/script-generate-main.f tools/unicode/script-verify-main.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
