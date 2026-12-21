---
title: Name the packages of src/arch/x86-64 after their files
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:40.045677+01:00"
---

Problem: 9 files in src/arch/x86-64 define a package not named after the file, or none: src/arch/x86-64/asm.f src/arch/x86-64/boot.f src/arch/x86-64/disasm.f src/arch/x86-64/fault.f src/arch/x86-64/float.f src/arch/x86-64/icode.f src/arch/x86-64/kernel.f src/arch/x86-64/rt.f src/arch/x86-64/target.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): each file follows the module rule (docs/forth.md "Packages"): a subject's files are parts of its package, named for sub-subjects, never operations, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
