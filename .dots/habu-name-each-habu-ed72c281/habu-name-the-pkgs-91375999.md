---
title: Name the packages of src/lib/browser after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.336631+01:00"
---

Problem: 3 files in src/lib/browser open a directory-prefixed package (BROWSER-EVENT), the fake namespace docs/forth.md "Packages" forbids: src/lib/browser/event.f src/lib/browser/host-test.f src/lib/browser/host.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
