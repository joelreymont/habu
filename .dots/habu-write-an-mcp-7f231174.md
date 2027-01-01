---
title: "Take MCP arguments and results in pieces"
status: open
priority: 2
issue-type: task
created-at: "2026-12-30T07:56:49.529710+01:00"
---

Problem (phil, Zen): for a client that takes parts, src/lib/net/mcp.f's PARTED$ builds and parses the whole result again for each part. A server tool reads its arguments parsed from the whole request, and the MCP client builds a call's arguments and keeps its whole reply (TRANSFER), so otto's niwad holds each app version it passes to and from Zen several times. Acceptance: a server tool reads its arguments in pieces, and the client sends a call's arguments and takes its result in pieces; the parts of one result cost no build and parse of the whole for each. Depends: habu-send-and-take-68dd42a7. Claim: unassigned.
