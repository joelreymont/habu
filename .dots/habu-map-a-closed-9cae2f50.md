---
title: "Map a closed handle's read to EBADF on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T00:39:49.381576+01:00"
---

READ-ROW (src/os/windows-x86-64/rows.f, after ERRNO-PUSH,) maps every ReadFile failure but ERROR_BROKEN_PIPE to EIO, where WRITE-MAP, (src/os/windows-x86-64/sys.f:121-127) maps ERROR_INVALID_HANDLE to EBADF and ERROR_INVALID_PARAMETER to EINVAL, as POSIX answers. Found by the socket-read hunt (2026-12-20): aio-test.f:846's read of a closed handle answered -1 with errno EIO while GetLastError was 6. Acceptance: a read of a handle that is not open answers -1 with errno EBADF on PULSAR; a rows-test case that fails without the mapping.
