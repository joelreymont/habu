---
title: Name the packages of src/habu after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.582328+01:00"
---

Problem: 20 files in src/habu define a package not named after the file, or none: src/habu/boot-cells.f src/habu/boot-x64.f src/habu/crash-x64.f src/habu/debug-watch.f src/habu/driver-io.f src/habu/intern-table.f src/habu/kernel-format.f src/habu/kernel-x64.f src/habu/link-band.f src/habu/link-copy.f src/habu/link-data.f src/habu/link-map.f src/habu/main.f src/habu/primitive-registry.f src/habu/primitive-source.f src/habu/prims.f src/habu/stepper.f src/habu/t0-emit.f src/habu/t0.f src/habu/verify-source.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
