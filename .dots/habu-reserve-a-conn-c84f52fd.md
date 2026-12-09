---
title: "Reserve a connection's body room when it writes"
status: active
priority: 2
issue-type: task
created-at: "2026-12-09T11:22:40.648167+01:00"
---

Problem: ARENA-OPEN (src/lib/net/http-arena.f:311) reserves JSON-START, 1 MiB, for every accepted connection before any request (REMAKE-JSON :280-284), so a server's memory grows with the connections it holds, not with what it writes: 7.08 GB resident in a test peer holding 9,459 connections (Zen hunt-peer, 2026-12-09). Acceptance: an accepted connection holds no body room until it writes a response, measured by RSS against idle connections; HTTP tests pass. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/habu-arena.
