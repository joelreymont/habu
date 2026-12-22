---
title: Answer a macOS errno text by its own length
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T06:27:54.917457+01:00"
---

Problem: FS:ERRNO$ (src/lib/fs.f:143-153) reads OS-FILE:ERRNO-TEXT (src/lib/os-file/posix.f:474-476) into the 64-byte FS-ABI TEXT band (fs.f:51, layout.f:1100); macOS's XSI strerror_r answers ERANGE for a text that does not fit, and ERRNO$ then throws E-SPAN-CAPACITY, which would replace the code FS:ERRNO-STOP or CANNOT-END states. Linux (glibc's __xpg_strerror_r, whose longest text fits) and Windows (the strerror-r row in src/os/windows-x86-64/rows.f: TEXTS,'s texts at most 33 bytes, UNKNOWN-TEXT,'s at most 25) never throw. No current macOS errno text is near 64 bytes. Acceptance: on macOS ERRNO$ answers libc's own fixed text by its length (sys_nerr and sys_errlist[e], 'Unknown error: N' composed beyond them, as the Windows row's UNKNOWN-TEXT, does), no fixed cap and no throw on any platform; run on a macOS host. Depends: a macOS host to run it (the M1 Mac Studio). Claim: unassigned.
