---
title: "Write an MCP tool's result into the response in pieces"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.529710+01:00"
---

Problem (phil, Zen): src/lib/net/mcp.f:1423 RESULT! keeps a tool's result, :790 WRITE-REPLY writes it again into the reply, and src/lib/net/http-response.f:309 JSON! holds the body: a 10.8 MB nodes reply adds 41 MB; for a client that takes parts, :1469 builds and parses the whole result again for each part; a content block of bytes is base64-encoded whole (a 16.9 MB file adds 78 MB). Acceptance: a tool writes its result once, piece by piece, into the response, bytes base64-encoded as they are sent; a fault after the first piece leaves the client a response it cannot take for a whole result, and is logged. Depends: habu-send-and-take-68dd42a7. Claim: unassigned.
