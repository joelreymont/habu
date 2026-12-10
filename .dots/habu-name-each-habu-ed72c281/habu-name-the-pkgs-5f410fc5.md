---
title: Name the packages of src/lib/html after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:41.649212+01:00"
closed-at: "2026-12-11T00:19:20.267612+01:00"
---

Problem: 3 files in src/lib/html define a package not named after the file, or none: src/lib/html/encoding.f src/lib/html/form-test.f src/lib/html/form.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
