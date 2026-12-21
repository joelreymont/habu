---
title: Name the packages of src/os/windows-x86-64 after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.590354+01:00"
---

Problem: 5 files in src/os/windows-x86-64 define a package not named after the file, or none: src/os/windows-x86-64/boot.f src/os/windows-x86-64/fault-frame.f src/os/windows-x86-64/rows.f src/os/windows-x86-64/kernel.f src/os/windows-x86-64/sys.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
