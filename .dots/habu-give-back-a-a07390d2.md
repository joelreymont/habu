---
title: Give back a large MCP request
status: active
priority: 2
issue-type: task
created-at: "2026-12-24T06:34:47.503320+01:00"
---

Problem: a client's request vector (src/lib/net/mcp.f CALL-REQUEST) grows by doubling as the arguments are written into it and keeps its size until the client closes, so a task that sent one 24 MB file through tools/call holds about 63 MB from then on (measured in Tender's upload, 2026-12-24). Acceptance: the room for the arguments is reserved once, before they are written, and a large request's room is given back once its exchange ended; a small request reuses the first room as now. Depends: none. Claim: unassigned.
