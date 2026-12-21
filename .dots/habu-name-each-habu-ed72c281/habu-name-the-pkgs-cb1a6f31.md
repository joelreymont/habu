---
title: Name the packages of src/lib/adt after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:42.579012+01:00"
---

Problem: 2 files in src/lib/adt define a package not named after the file, or none: src/lib/adt/option.f src/lib/adt/result.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
