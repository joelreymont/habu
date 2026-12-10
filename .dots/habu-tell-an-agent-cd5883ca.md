---
title: Tell an agent its spend in each tool answer
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T18:20:01.158736+01:00"
---

Problem: src/lib/net/agent.f keeps a run's remaining budget to itself (LEFT, LIMITED?), so a model with a limit never learns what it has spent; Tender's fetcher-build lead spent $5.63 of $6 studying and left its coder $0.37. Acceptance: in a run with a limit, each tool answer ends with one line giving the run's spend against its limit; a run without a limit answers as before. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/spend-line.
