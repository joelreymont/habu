---
title: "Tell a handler's work that its request is no longer wanted"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T18:01:31.415477+01:00"
---

Problem: an HTTP handler runs to completion after its peer closes the connection, and an MCP notifications/cancelled for a running request is answered 202 but stops nothing (http.f ANSWER/HANDLE-REQUEST/DISPATCH; mcp.f NOTIFIED); Zen keeps a fixed 5 s query limit only to stop work nobody waits for (carl, /tmp/carl-dlfact/jerry-cancel.md, measured: 120 s of a core after a client left at 1 s). Acceptance: a handler's work can learn its request was dropped (peer closed, or MCP cancelled it) where it checks its clock, so Zen can stop and delete its limit; design first. Depends: none. Claim: jerry.
