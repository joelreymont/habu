---
title: Carry unpaired surrogates through Windows arguments
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:02:54.099804+01:00"
closed-at: "2026-12-02T13:53:32.351606+01:00"
---

Problem: arguments and environment strings now reach a program as WTF-8 (boot.f TO-WTF8,) and OS-FILE converts WTF-8 back (os-file/windows.f >WIDE-CAP), but the kernel's environment lookup still converts names with MultiByteToWideChar (src/os/windows-x86-64/rows.f TO-UTF16, for env-match; MB_ERR_INVALID_CHARS), which rejects a lone surrogate's WTF-8 form, so a variable whose name holds one cannot be found by that name. Acceptance: a windows-x86-64 program finds an environment variable whose name holds a lone surrogate by the WTF-8 name it was given, and no MultiByteToWideChar import remains. Depends: none. Claim: unassigned.
