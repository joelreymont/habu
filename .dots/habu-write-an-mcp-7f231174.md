---
title: "Write an MCP tool's result into the response in pieces"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.529710+01:00"
---

Problem (phil, Zen): src/lib/net/mcp.f:1423 RESULT! keeps a tool's result, :790 WRITE-REPLY writes it again into the reply, and src/lib/net/http-response.f:309 JSON! holds the body: a 10.8 MB nodes reply adds 41 MB; for a client that takes parts, :1469 builds and parses the whole result again for each part; a content block of bytes is base64-encoded whole (a 16.9 MB file adds 78 MB). A server tool's arguments and the MCP client's call hold their bodies whole too: a tool reads its arguments parsed from the whole request, and the client builds a call's arguments and keeps its whole reply (TRANSFER), so otto's niwad holds each app version it passes to and from Zen several times. Acceptance: a tool writes its result once, piece by piece, into the response, bytes base64-encoded as they are sent; a fault after the first piece leaves the client a response it cannot take for a whole result, and is logged; a server tool reads its arguments in pieces, and the client sends a call's arguments and takes its result in pieces. Depends: habu-send-and-take-68dd42a7. Claim: unassigned.
