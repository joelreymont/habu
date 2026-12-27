---
title: Give a long MCP result in parts
status: active
priority: 2
issue-type: task
created-at: "2026-12-27T08:49:49.817269+01:00"
---

Problem: src/lib/net/mcp.f sends a tool's result whole, whatever its length.
A client may cut it: the ChatGPT desktop app keeps 10,000 tokens of a result,
about 40,000 bytes, and drops the middle, so its model answers from what is
left without knowing what it missed. Of Tender's replies on real data 222 of
789 tender cards, up to 280,087 bytes, and every page of its longest list are
longer than that. Each tool dividing its own replies would be the same code in
every server's every tool.
Acceptance: a server states once how many bytes of a result its caller reads;
a longer one comes as a part that names where to read on, for every tool; a
tool that does more than read is not run again for the rest; a server that
states nothing answers as before.
Depends: Joel's approval of the one new public word, MCP:RESULT-LIMIT!.
Claim: agent=kevin workspace=.jj-ws.noindex/kevin-json
