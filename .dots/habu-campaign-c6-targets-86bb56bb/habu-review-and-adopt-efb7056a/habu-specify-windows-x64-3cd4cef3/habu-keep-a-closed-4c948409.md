---
title: "Keep a closed socket's rows out of reused handles"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T17:56:52.566202+01:00"
---

Problem: src/lib/aio/windows.f keeps a socket row by its SOCKET value after the socket closes (aio.f POLL allows a close while armed), Windows reuses the value for the next socket, and a WSAEventSelect selection belongs to the socket, not the task. So when task A's armed socket closes and task B arms a new socket with the same value before A's next Q-WAIT, A's WSAPoll answers B's socket ready, A ends its closed ticket ready and ROW-TAKE's UNSELECT (or Q-RELEASE) clears B's selection: B gets no wake until its deadline. Linux is immune (epoll forgets a closed file; each task has its own epoll). Acceptance: on windows-x86-64, a socket closed while armed in one task never wakes, ends or clears the wait of another task's later socket with the same handle value, shown by a two-task probe on pulsar. Depends: none. Claim: unassigned.
