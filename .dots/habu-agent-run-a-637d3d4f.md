---
title: "AGENT: run a tool by one field, and test a halt in a worker"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T11:44:41.269646+01:00"
---

Problem: in src/lib/net/agent.f a tool's works flag, set in TOOL+ and WORKER+, and the process-wide deferred word WORKED together say what one field holding the word that runs the tool would; and no case of agent-test.f halts a task while a worker's call rests, so a WORKER-CALLED that stopped freeing its worker on a halt would pass (review of the worker agents, 2026-12-10). Acceptance: the flag and the deferred word are gone, and agent-test.f halts a task during a worker's call and finds CLOSE clean, the turn counted and the worker freed. Depends: none. Claim: unassigned.
