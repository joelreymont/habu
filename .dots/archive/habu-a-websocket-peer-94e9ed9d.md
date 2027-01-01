---
title: A WebSocket peer that reads slowly is kept
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T06:27:58.476581+01:00"
closed-at: "2027-01-01T06:30:09.169251+01:00"
---

Problem: src/lib/net/ws.f STALLED?, SILENT? and UNANSWERED? time a peer by what the kernel took of the socket's queue, and the kernel's send buffer, megabytes long, takes more only once a good part of it is read: a peer reading 7.3 MB at 60 KB/s is lost after one stall. Acceptance: each of the three waits starts over while the peer acknowledges bytes, the close's until it has acknowledged the close; ws-test.f SLOW-CASE gets two long frames whole, its ping and its close answered; a peer that reads nothing is lost with its line as before; no system call is added while a peer keeps up. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-wsslow
