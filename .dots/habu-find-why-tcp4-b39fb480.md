---
title: Find why tcp4-test fails on Windows
status: closed
priority: 2
issue-type: task
created-at: "2026-12-19T22:25:50.561567+01:00"
closed-at: "2026-12-19T22:52:00.000000+01:00"
close-reason: "Cases 133, 255 and 262: each OS-SOCKET call on a socket answers EBADF when Winsock fails WSAENOTSOCK on a closed handle (os-socket/windows.f CLOSED-AS-BADF); they pass on PULSAR. Case 12 is dot habu-count-only-the-3750ebcb."
---

Problem: at Habu master 650b645f, the first Windows run of src/lib/net/tcp4-test.f since 8b7a18c7 (PULSAR, 2026-12-19, stuart's host-threads fix lane, log /tmp/stuart-tcp4win/pulsar.log) fails 4 cases: case 12 'a task parked in a wait costs no thread but its own' expected 2 threads, got 5; cases 133, 255 and 262 expected EBADF (9) on a closed connection, got 88. Acceptance: each cause found and fixed where it is, and tcp4-test passing on Windows.

Cause (stuart-tcp4win hunt, 2026-12-19, at master 27466037): two causes. Cases 133, 255 and 262: recv, ioctlsocket FIONREAD and setsockopt TCP_NODELAY on a closed socket return WSAENOTSOCK (10038), which os-socket/windows.f:197 maps to 88 (Linux ENOTSOCK, since 7e77d5cb), while os-socket.f:1-3 and os-socket/windows.f:2-4 require each call to answer as its POSIX twin does, which is EBADF; Winsock gives 10038 for a closed socket and for a non-socket handle alike, and GetHandleInformation tells them apart (it fails with 6 on a closed socket, succeeds on a live socket and on stdin). aio/windows.f:185-186 answers 88 for WSAEventSelect on a closed socket the same way, where epoll_ctl answers EBADF. Case 12 is a separate cause in the test (dot habu-count-only-the-3750ebcb). Reproducer: /tmp/stuart-sockbadf/probe/tcp4-probe.f and run1.log.

Settled (stuart, 2026-12-19, long-term rule): a Winsock call that fails with 10038 answers EBADF when GetHandleInformation fails on the handle, else ENOTSOCK, through one private check in os-socket/windows.f behind each public call's name; WSA-POLL stays raw (aio/windows.f:348-349 relies on its raw WSAENOTSOCK); aio/windows.f's WSAEventSelect failure uses the same check.
