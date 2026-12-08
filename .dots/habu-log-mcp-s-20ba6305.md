---
title: "Log MCP's and BEARER's remaining outside failures"
status: open
priority: 3
issue-type: task
created-at: "2026-11-06T13:06:47.381226+02:00"
---

Problem: outside failures reach the caller with no line naming their cause, against card section 6 and Joel 2026-10-31 'make sure model library logs failures, errors, etc. dumping the textual reason': BEARER's key-set FETCH (src/lib/net/bearer.f) drops CURL:INIT's failure (`failed OF drop -1`), and an unreachable, non-200 or truncated key endpoint becomes ADMIT?'s 503 or a 401 with no line; a broken issuer key (CHOSEN) shows only the HTTP server's generic throw line; MCP's PREPARE (src/lib/net/mcp.f) throws E-TRANSFER with no line when the call's time limit has passed between pages. ADMIT?'s 401s are the requester's input and stay silent. Acceptance: one line per failure naming the curl code, status, time limit or cause, never a secret (no URL userinfo or query, no token, no form); bearer-test, test-issuer-test and mcp-test capture stderr for each. Depends: none. Claim: unassigned.
