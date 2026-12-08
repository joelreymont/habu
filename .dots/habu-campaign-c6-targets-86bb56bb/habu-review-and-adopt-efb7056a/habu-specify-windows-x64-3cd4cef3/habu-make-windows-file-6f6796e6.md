---
title: "Make Windows file answers match Linux's"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.361257+01:00"
closed-at: "2026-12-08T10:02:41.158104+01:00"
close-reason: "stale: no longer applies"
---

Problem: the Windows OS-FILE form (src/lib/os-file/windows.f) answers differently from Linux where Win32 does: `file/../x` is ENOENT where Linux says ENOTDIR, as Win32 folds `..` before it looks the path up; a hard link named `new/` succeeds and makes `new` where Linux answers ENOENT; renaming a file over a directory is EACCES, not EISDIR; unlinking or renaming `.` is EACCES where Linux answers EISDIR and EBUSY; a rename over a file another process holds open without share-delete is EACCES; ctime reads the write time where FileBasicInfo has the change time (src/lib/fs.f FD-CTIME-SIZE); PREAD moves the descriptor's file position (ReadFile with an OVERLAPPED offset does), where pread leaves it. Acceptance: the FS tests' cases for these answers pass on windows-x86-64 as on Linux. Depends: none. Claim: unassigned.
