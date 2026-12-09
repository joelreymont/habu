---
title: Pass fd-test on Windows
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T03:36:55.967115+01:00"
---

Problem: bin\hb.exe --load src\lib\fd-test.f fails three assertions on Windows: MODE-THEN-SEEK (fd-test.f:590) sets 0640, which Windows cannot hold (only the owner-write bit maps, HANDLE-MODE), and reads 0666; MTIME-READ-BACK (:608) sets 123456789 ns and reads 123456700, a FILETIME's 100 ns rounding down that POSIX allows; ERRNO-LEFT (:725) gets EINVAL from lseek on a pipe, where POSIX gives ESPIPE (src/lib/os-file/windows.f LSEEK calls SetFilePointerEx, which answers ERROR_INVALID_PARAMETER). Acceptance: fd-test passes on Windows and Linux; LSEEK on a pipe or character device answers ESPIPE; FD:MODE! and FD:MTIME! state what Windows keeps. Depends: none. Claim: unassigned.
