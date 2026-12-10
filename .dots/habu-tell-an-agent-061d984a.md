---
title: "Tell an agent's caller which turn compacted its window"
status: active
priority: 2
issue-type: task
created-at: "2026-12-11T00:26:40.601196+01:00"
---

Problem: src/lib/net/agent.f compacts the window (ITEM-TAKEN, WINDOW-EMPTIED) without telling its caller, so Tender's lead builder (tenderd/building.f HELD) answers a read of text the window lost as already held, and the model is told something false. AGENT has no public word for it. Acceptance: a public AGENT word gives the agent's own turn whose reply last compacted the window, 0 where none has; agent-test's compaction case shows the compacting turn and a run that never compacts shows 0. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-compact.
