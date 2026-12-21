---
title: Name the packages of src/lib/power after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:43.110645+01:00"
---

Problem: 1 files in src/lib/power define a package not named after the file, or none: src/lib/power/macos.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
