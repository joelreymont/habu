---
title: "AGENT: measure compaction on the live API"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:35:22.917017+01:00"
---

Problem: AGENT compacts through /responses/compact with the system text sent as a developer message (agent.f COMPACT-SENT, WINDOW-TAKEN); the provider's guide says a compacted window can retain items of the previous window, so the system text may come back and be sent twice after each compaction (feature review F2). The provider also documents compaction inside an ordinary Responses request (context_management, compact_threshold), which could replace AGENT's counting and compacting states, its two extra calls and OUTPUT$'s compaction answer. Acceptance: measured on gpt-6.1-terra and reported: the item types /responses/compact answers for a developer message and two items; whether an ordinary request with context_management compacts, what its reply holds and how its usage bills; whether usage carries cache_write_tokens_details. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-measure.
