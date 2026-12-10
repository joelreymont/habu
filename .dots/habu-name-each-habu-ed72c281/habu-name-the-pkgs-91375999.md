---
title: Name the packages of src/lib/browser after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.336631+01:00"
closed-at: "2026-12-11T00:19:20.956696+01:00"
---

Problem: 5 files in src/lib/browser define a package not named after the file, or none: src/lib/browser/app-test.f src/lib/browser/app.f src/lib/browser/event.f src/lib/browser/host-test.f src/lib/browser/host.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
