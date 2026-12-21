---
title: Name the packages of src/compiler/native after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.021882+01:00"
---

Problem: 7 files in src/compiler/native define a package not named after the file, or none: src/compiler/native/abi.f src/compiler/native/callback-stub.f src/compiler/native/definition.f src/compiler/native/dict.f src/compiler/native/emission.f src/compiler/native/publish.f src/compiler/native/shadow.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
