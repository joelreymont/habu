---
title: "Share the image readers' checked access"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:44:44.518286+01:00"
---

Problem: src/os/windows/pe.f:270-286, src/os/linux/elf.f:398-414 and src/os/macos/macho.f:358-366 each keep a private copy of the bounds-checked extent read of an untrusted image (CHECK, AT, U8@, U16@, U32@, U64@); only the rejection text differs. Acceptance: one checked extent read that the three readers call; tools/image-size-lib.f reports for ELF, Mach-O and PE images unchanged. Depends: none. Claim: unassigned.
