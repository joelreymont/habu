---
title: Name the packages of src/compiler/target after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:41.830871+01:00"
---

Problem: 2 files in src/compiler/target define a package not named after the file, or none: src/compiler/target/model.f src/compiler/target/native-binding.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
