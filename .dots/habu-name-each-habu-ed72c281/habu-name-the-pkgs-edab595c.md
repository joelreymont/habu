---
title: Name the packages of src/lib/xml after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.153823+01:00"
---

Problem: 7 files in src/lib/xml define a package not named after the file, or none: src/lib/xml/names.f src/lib/xml/read.f src/lib/xml/reject.f src/lib/xml/scalar.f src/lib/xml/source.f src/lib/xml/state.f src/lib/xml/write.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
