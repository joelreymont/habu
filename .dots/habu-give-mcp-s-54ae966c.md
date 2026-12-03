---
title: "Give MCP's client a server's JSON-RPC error"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T21:00:30.498814+01:00"
---

Problem: src/lib/net/mcp.f RESULT$ throws E-RESPONSE for any status outside 2xx before reading the body, so a caller of MCP:CALL never sees a JSON-RPC error such as the server's own unknown-tool reply (400, -32602) (otto, Niwa, 2026-12-03). Acceptance: a reply whose body is a JSON-RPC error for the request (its id or null), at any status but E-DENIED's and E-UNAVAILABLE's, throws the new MCP:E-SERVER-ERROR through REASON with the error's message and code as its text, logged; E-RESPONSE's text no longer covers it; MCP's codes move to one block -9420..-9439 since -9480..-9489 is full; a test calls an unlisted tool on a Habu server and reads the reason; installed, Tender's owner told that its text quoting -9487 changes. Depends: none. Claim: unassigned.
