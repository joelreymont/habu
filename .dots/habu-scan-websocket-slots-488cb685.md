---
title: "Scan WebSocket slots by POOL:BOUNDS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:55:42.117171+01:00"
---

Problem: src/lib/net/ws.f:260-261 keeps LOW and HIGH, its own span of every slot number SLOTS claimed (set in CLAIM :1435-1436, walked by the scans at :1203 :1265 :1295 :1628 :1638 :1678); POOL:BOUNDS (src/lib/pool.f:271-277) gives that span and landed beside it, so the two duplicate one fact. Acceptance: LOW and HIGH are gone, every scan walks SLOTS POOL:BOUNDS, and the websocket suite passes. Depends: none. Claim: unassigned.
