---
title: "Report a Windows program's size"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:03:26.171224+01:00"
---

Problem: tools/image-size-lib.f REJECT (:65) and OPEN (:69) read only ELF and Mach-O, so `hb-build --target windows-x86-64 --size-report` writes the PE and then exits 65 'image-size: not a Habu program' (zzusage main.f, 221,184 bytes); a Windows program's size cannot be watched. Acceptance: the size report classes every byte of a windows-x86-64 program, its classes summing to the file's length, and a test builds one with --size-report. Depends: none. Claim: unassigned.
