---
title: "Hand the transcript word the agent's context"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T14:32:58.549180+01:00"
---

Problem: src/lib/net/agent.f TRANSCRIPT! takes [ str -- ], so the word that keeps a run's transcript cannot tell which run or harness object the entry belongs to; every other AGENT callback (the tool body, setup, answer) gets the agent's context. Tender's build transcript had to keep a per-task global to find its build. Acceptance: TRANSCRIPT! takes [ n str -- ], the agent's context first, and a worker's entries reach the lead's word with the lead's context; agent-test shows the context arriving. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/tctx.
