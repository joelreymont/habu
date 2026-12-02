---
title: Test the arch and OS for the Microsoft x64 call
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T14:58:32.105915+01:00"
---

Problem: src/lib/ffi-callback.f INT-REGS and POSITIONAL? and src/lib/ffi-abi.f:1735 and :1758 test HB-TARGET-WINDOWS? alone to mean the Microsoft x64 convention, which a windows-aarch64 target would get wrong; ffi-abi.f's MS-X64? tests both. Acceptance: every such site tests the architecture and the OS (HB-TARGET-X86-64? HB-TARGET-WINDOWS? and, or MS-X64?); windows-x86-64 programs stay byte-identical. Depends: none.
