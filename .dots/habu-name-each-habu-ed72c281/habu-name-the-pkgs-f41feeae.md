---
title: Name the packages of tools/unicode after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.558147+01:00"
---

Problem: 8 files in tools/unicode open a directory-prefixed package (UNICODE-CASE-VERIFY), the fake namespace docs/forth.md "Packages" forbids: tools/unicode/case-verify.f tools/unicode/class-verify.f tools/unicode/collate-generate-main.f tools/unicode/collate-generate.f tools/unicode/collate-verify-main.f tools/unicode/compose-verify.f tools/unicode/decompose-verify.f tools/unicode/script-verify.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
