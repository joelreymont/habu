---
title: Name the packages of src/lib/odata after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.474866+01:00"
---

Problem: 5 files in src/lib/odata define a package not named after the file, or none: src/lib/odata/expand.f src/lib/odata/filter.f src/lib/odata/key.f src/lib/odata/metadata.f src/lib/odata/response.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
