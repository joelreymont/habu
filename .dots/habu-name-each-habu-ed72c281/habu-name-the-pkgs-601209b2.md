---
title: Name the packages of src/lib/unicode after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.886680+01:00"
closed-at: "2026-12-11T00:19:20.333261+01:00"
---

Problem: 14 files in src/lib/unicode define a package not named after the file, or none: src/lib/unicode/case-data.f src/lib/unicode/class-data.f src/lib/unicode/class.f src/lib/unicode/compose-data.f src/lib/unicode/decompose-data.f src/lib/unicode/decompose.f src/lib/unicode/line-break-test.f src/lib/unicode/line-break.f src/lib/unicode/script-data.f src/lib/unicode/script.f src/lib/unicode/simple-fold-data.f src/lib/unicode/table.f src/lib/unicode/visible-data.f src/lib/unicode/visible.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
