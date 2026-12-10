---
title: Name the packages of src/lib/secret after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.066925+01:00"
closed-at: "2026-12-11T00:19:20.452863+01:00"
---

Problem: 9 files in src/lib/secret define a package not named after the file, or none: src/lib/secret/azure.f src/lib/secret/dir-test.f src/lib/secret/dir.f src/lib/secret/linux-test.f src/lib/secret/linux.f src/lib/secret/macos-test.f src/lib/secret/macos.f src/lib/secret/windows-test.f src/lib/secret/windows.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
