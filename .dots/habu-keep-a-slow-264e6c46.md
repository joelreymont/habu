---
title: Keep a slow WebSocket peer on Windows
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T08:13:51.179649+01:00"
---

Problem: src/lib/net/ws.f's PROGRESS does nothing on Windows, as TCP4 has no UNSENT there (src/lib/net/tcp4.f says Winsock reports no such count), so a peer that reads a large message slowly is dropped at the stall wait there and kept on Linux and macOS. Windows 10 1703 and later answers WSAIoctl SIO_TCP_INFO with the bytes sent, in flight and sent again. Acceptance: on Windows a peer that keeps acknowledging is kept as on the other systems, by test-ws-peer's cases, or the fact that rules it out stands in tcp4.f. Depends: none. Claim: unassigned.
