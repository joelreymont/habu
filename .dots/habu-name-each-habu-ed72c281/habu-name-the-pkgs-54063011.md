---
title: Name the packages of src/compiler after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.128896+01:00"
---

Problem: 7 files in src/compiler define a package not named after the file, or none: src/compiler/binding.f src/compiler/digest.f src/compiler/fixed-body.f src/compiler/native-effect.f src/compiler/numeric-policy.f src/compiler/target.f src/compiler/workspace.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
