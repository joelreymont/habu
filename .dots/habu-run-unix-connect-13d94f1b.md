---
title: "Run UNIX:CONNECT on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T01:41:10.634060+01:00"
---

Problem: UNIX:CONNECT connects non-blocking and answers WSAEWOULDBLOCK (EINPROGRESS) as failed EAGAIN; if Winsock answers WSAEWOULDBLOCK on an AF_UNIX connect even when the listener has room, every Windows CONNECT fails. Untested: unix-test runs on Windows but no Windows host ran it (UNIX lane, 2026-12-21). Acceptance: unix-test passes on a windows-x86-64 host (bind, connect, accept, read and write, the full-queue case), or CONNECT is fixed until it does. Also: FS's Windows MODE (src/lib/os-file/windows.f:1310-1314) maps only name-surrogate reparse tags to S-IFLNK, so an AF_UNIX socket file (IO_REPARSE_TAG_AF_UNIX 0x80000023) stats as S-IFREG|0666, and HTTP's unix listener then refuses a stale socket file left by STOP instead of removing it; MODE maps the AF_UNIX tag to S-IFSOCK, with an FS test, and HTTP's restart over a stale socket works on Windows. Depends: none. Claim: unassigned.
