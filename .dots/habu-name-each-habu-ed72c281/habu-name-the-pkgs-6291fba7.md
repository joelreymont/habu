---
title: Name the packages of src/arch/arm64 after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.084801+01:00"
---

Problem: 7 files in src/arch/arm64 define a package not named after the file, or none: src/arch/arm64/asm.f src/arch/arm64/boot.f src/arch/arm64/disasm.f src/arch/arm64/icode.f src/arch/arm64/machine.f src/arch/arm64/mnem.f src/arch/arm64/target.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
