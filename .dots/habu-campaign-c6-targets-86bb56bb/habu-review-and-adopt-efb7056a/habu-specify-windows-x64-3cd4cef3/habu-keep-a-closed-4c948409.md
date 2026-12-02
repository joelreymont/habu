---
title: "Keep a closed socket's rows out of reused handles"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:56:52.566202+01:00"
closed-at: "2026-12-02T18:25:43.998254+01:00"
---

Problem: a socket task A armed has a row in A's Windows queue keyed by its SOCKET value (src/lib/aio/windows.f ROW-ARM), and A's close (src/lib/net/tcp4.f CLOSE-RAW, src/lib/net/datagram.f CLOSE) goes straight to closesocket, so the row outlives the socket. Windows hands the value to task B's next socket. A's next wait then polls the stale row and ends A's closed ticket ready on B's data (ROWS-TAKE, ROW-TAKE); A's deadline (EXPIRE-TOP, DISARM, Q-DISARM, ROW-DROP, UNSELECT) or A's end (SCRUB, Q-RELEASE) clears B's WSAEventSelect selection, so B sleeps to its deadline. Linux has it too: A's chain outlives the close, so A's next arm of the number (CHAIN-REARM after a sibling's DISARM, or a POLL of a new socket) adds the new file to A's epoll and A's closed ticket ends ready on it. Acceptance: on windows-x86-64, a socket closed while armed in one task never wakes, ends or clears the wait of another task's later socket with the same handle value, shown by a two-task probe on pulsar. Depends: none. Claim: unassigned.
