---
title: Name the packages of src/compiler/native after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.021882+01:00"
---

Problem: 10 files in src/compiler/native define a package not named after the file, or none: src/compiler/native/abi.f src/compiler/native/callback-stub.f src/compiler/native/definition.f src/compiler/native/dict.f src/compiler/native/emission.f src/compiler/native/frame.f src/compiler/native/machine.f src/compiler/native/publish.f src/compiler/native/regfile.f src/compiler/native/shadow.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
