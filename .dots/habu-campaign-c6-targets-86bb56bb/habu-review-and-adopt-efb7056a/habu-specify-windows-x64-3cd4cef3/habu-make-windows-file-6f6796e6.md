---
title: "Make Windows file answers match Linux's"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T12:02:03.361257+01:00"
---

Problem: the Windows OS-FILE form (src/lib/os-file/windows.f) answers differently from Linux where Win32 does: a path through a file is ENOENT (ERROR_PATH_NOT_FOUND) where Linux says ENOTDIR; unlinking a directory is EACCES, not EISDIR; rmdir of a junction removes it where Linux answers ENOTDIR for a symlink; a rename over a file another process holds open without share-delete, or over a read-only file, is EACCES (SetFileInformationByHandle FileRenameInfoEx with POSIX semantics renames over both); FS:REPLACE-STAGED of a read-only target syncs its sibling after making it READONLY through a read-only handle, which Windows cannot reopen for the flush (EACCES); ctime reads the write time where FileBasicInfo has the change time (src/lib/fs.f FD-CTIME-SIZE); PREAD moves the descriptor's file position (ReadFile with an OVERLAPPED offset does), where pread leaves it. OS-FILE:CHMOD's Windows form is the bare chmod row, which no Windows build links (E-LINK-FOREIGN-WORD), so FS:CHMOD-MODE and FS:CHMOD-X do not build for windows-x86-64. Acceptance: the FS tests' cases for these answers pass on windows-x86-64 as on Linux. Depends: none. Claim: unassigned.
