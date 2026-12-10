---
title: Name the packages of src/lib/test after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.653732+01:00"
closed-at: "2026-12-11T00:19:21.233671+01:00"
---

Problem: 14 files in src/lib/test define a package not named after the file, or none: src/lib/test/allocator-cases.f src/lib/test/counting-allocator.f src/lib/test/eval.f src/lib/test/fifo.f src/lib/test/subject-report.f src/lib/test/suite.f src/lib/test/wait.f src/lib/test/xmodem-frame.f src/lib/test/assert-test.f src/lib/test/assert.f src/lib/test/ending.f src/lib/test/record.f src/lib/test/runner.f src/lib/test/subject-child.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
