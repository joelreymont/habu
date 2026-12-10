---
title: "AGENT: compact a long window"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T07:53:18.972903+01:00"
blocks:
  - habu-agent-a-tool-6919bad3
---

Problem: an agent's window only grows, so a long run passes the model's long-context price line (Zen compacts its reason calls there, zen src/get.f PRICE-LINE). Acceptance: before a turn whose input would reach the model's long-context line, AGENT compacts the window through MODEL:COMPACT, keeping its shared and per-run text in front, and goes on; agent-test.f shows it. Depends: the AGENT loop dot. Claim: agent=stuart workspace=.jj-ws.noindex/agent-compact.
