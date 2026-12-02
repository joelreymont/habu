---
title: Route the remaining socket calls through OS-SOCKET
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.580171+01:00"
---

Problem: after the OS-SOCKET move, src/lib/net/tcp4.f:236-245 (OWN-SOCKET, NONBLOCK) still calls fcntl; tcp4.f ENDPOINT!, udp4.f:81 and udp.f:45-60 pick the sockaddr layout with HB-TARGET-LINUX? else Darwin, so Windows would get Darwin's; src/lib/net/httpc.f:215-225 declares its own socket, connect, getsockopt, setsockopt, send, recv, close and getaddrinfo rows. Acceptance: these go through OS-SOCKET (non-blocking through OS-FILE or OS-SOCKET, layout chosen by the seam), so the Windows socket lane adds only the Windows form. Depends: none. Claim: unassigned.
