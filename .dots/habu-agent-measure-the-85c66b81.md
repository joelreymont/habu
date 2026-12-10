---
title: "AGENT: measure the provider's compaction with instructions and tools"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T08:44:16.615415+01:00"
---

Problem: OpenAI's compaction inside an ordinary request (context_management) compacts without echoing the developer message, but the server then counts nothing before the compaction item, the developer message included, so whether the system text still reaches the model after a compaction is unknown; nor is it measured with the system text sent as instructions, with strict function tools and a required tool call as AGENT sends them, or with the window sent only from the latest compaction item. AGENT cannot move to it until these are known. Acceptance: measured on gpt-6.1-terra and reported: whether instructions are counted and followed after a compaction; whether a reply carries a compaction item beside its one function call; the usage and cached tokens when the window is sent whole and when only from the latest compaction item; what the provider's docs say the client sends after a compaction. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-measure2.
