---
title: "Give back a large MCP reply's room"
status: active
priority: 2
issue-type: task
created-at: "2026-12-24T06:58:08.209751+01:00"
---

Problem: src/lib/net/mcp.f keeps a client's reply, list and message buffers at the largest size a reply ever had until CLOSE, so one reply of a large file holds tens of MB in every client for the process's life; only the request's room is given back (TRIM-REQUEST), and METHOD-REQUEST still doubles its room while it writes. Acceptance: after an exchange no buffer of a client holds more than its first room, whether it threw or not, and what a caller was handed stays valid for as long as its word says. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-mcpbuf.
