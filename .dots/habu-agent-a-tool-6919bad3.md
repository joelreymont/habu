---
title: "AGENT: a tool-calling agent loop on MODEL"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T07:53:18.959408+01:00"
---

Problem: Tender's fetcher builder holds its agent loop, model prices, spend, window and cache-first prompt layout in its own tenderd/building.f; Joel (2026-12-10): "build any model management, prompting, etc. code as habu libraries or in the model package as we want to be able to build agent harnesses for other purposes". Acceptance: package AGENT (src/lib/net/agent.f) runs a model with per-agent tools turn by turn on MODEL until a tool finishes or halts it or its spend reaches its limit, charging every token class the reply reports; agent-test.f shows it on scripted replies. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-core.
