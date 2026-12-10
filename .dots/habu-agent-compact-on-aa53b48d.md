---
title: "AGENT: compact on the provider's side"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:44:16.630747+01:00"
---

Problem: AGENT compacts through /responses/compact, and that endpoint hands the developer message back inside the window, so the system text is sent and billed twice after each compaction; it also costs AGENT two extra calls and the counting and compacting states. The provider compacts inside an ordinary request instead (context_management with compact_threshold). Acceptance: AGENT asks MODEL for compaction at its long-context line less the largest a tool's text adds (LONG-LINE less TEXT-CAP), sends the system text first as the developer message it sends today (the compaction item carries it; instructions would be copied into every compaction), keeps every item a reply returns and drops the window's items before the latest compaction item, as the provider's docs allow for stateless chaining; a turn's line says when its reply compacted; the counting and compacting states, their calls, and OUTPUT$'s compaction answer are gone. Depends: habu-model-compaction-inside-7af9c3ad, habu-agent-settle-a-7a20ea4b. Claim: agent=stuart workspace=.jj-ws.noindex/agent-provider-compact.
