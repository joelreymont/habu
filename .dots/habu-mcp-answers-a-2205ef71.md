---
title: "MCP answers a tool body's throw as a tool error"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:15:11.005790+01:00"
---

Problem: src/lib/net/mcp.f:1693-1699 answers a tool body's throw with HTTP 500 and JSON-RPC -32603; MCP's tools spec says errors that originate in a tool SHOULD come back in the result with isError true, so the calling model sees them, and keeps JSON-RPC errors for protocol faults. Consumers now tell -32603 apart (Kai src/store.f:184-187 retries it; Tender zen-client.f). Acceptance: a tool body's throw is answered as the long-term reading of the spec requires, its message still only the declared text (mcp.f:25-27), with consumers' handling updated by their owners. Depends: none. Claim: unassigned.
