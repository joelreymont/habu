---
title: "AGENT: a lead that briefs a worker agent"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:26:41.549758+01:00"
---

Problem: AGENT (src/lib/net/agent.f) runs one model at one effort, so a harness in which a higher model designs and briefs and another implements must open, limit, charge, report and close the second agent itself (Joel, 2026-12-10: the agent package "should support this 2-tier approach, with separate design or analysis model and implementation model", each with a configurable effort). Acceptance: AGENT:WORKER+ gives an agent a tool that runs a worker agent of its own model and effort to its end and answers with its result; one limit covers both, the turn lines and the transcript say whose each turn was, and the workers' spend can be read apart from the lead's. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-tier.
