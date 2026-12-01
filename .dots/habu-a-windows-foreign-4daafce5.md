---
title: A Windows foreign call fails on an untouched DATA page
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:43:21.811295+01:00"
---

Problem: Windows DATA is committed on first touch (src/os/windows-x86-64/sys.f:89-91: a call that hands the buffer to the kernel fails on an uncommitted page instead of faulting), and only the seam's WriteFile probes its buffer; FFI-CALL, (src/os/windows-x86-64/rows.f:120-126) cannot, since it knows no lengths. A program passing a fresh, never-written DATA buffer to a call that fills it in kernel mode (ReadFile) gets ERROR_NOACCESS with no rejection naming why. Acceptance: no foreign call on Windows fails because its buffer's DATA page is uncommitted; a test reads a file into a fresh buffer on Windows. Settled before lane 6's Windows OS-FILE words. Depends: none.
