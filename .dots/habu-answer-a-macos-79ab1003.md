---
title: Answer a macOS errno text by its own length
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T06:27:54.917457+01:00"
---

Problem: FS:ERRNO$ (src/lib/fs.f:138-145) reads OS-FILE:ERRNO-TEXT (src/lib/os-file/posix.f:433-439) into the 64-byte FS-ABI TEXT band (fs.f:43, layout.f:1093); macOS's XSI strerror_r answers ERANGE for a text that does not fit, and ERRNO$ then throws E-SPAN-CAPACITY, which would replace the code FS:ERRNO-STOP or CANNOT-END states. Linux (glibc strerror_r returns its own fixed text) and Windows (fixed texts, UNKNOWN-TEXT <= 25 bytes) never throw. No current macOS errno text is near 64 bytes. Acceptance: on macOS ERRNO$ answers libc's own fixed text by its length (sys_nerr and sys_errlist[e], 'Unknown error: N' composed beyond them, as Windows' UNKNOWN-TEXT does), no fixed cap and no throw on any platform; run on a macOS host. Depends: a macOS host to run it (the M1 Mac Studio). Claim: unassigned.
