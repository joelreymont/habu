---
title: "Give an agent's instructions a digest"
status: active
priority: 2
issue-type: task
created-at: "2026-12-12T22:00:50.523094+01:00"
---

Problem: a harness cannot say which instructions an agent ran with: AGENT's system text and tools as sent (TOOLS$) are private, so Tender's fetcher builds cannot be compared once their prompts change (Tender dot Tender-save-the-prompts-0d450260). Acceptance: a public AGENT:DIGEST$ ( ^agent -- str ) answers the SHA-256, in hex, of the agent's system text and its tools exactly as a send writes them, the same for two agents given the same texts and tools and different when either changes; tested. Depends: none. Claim: agent=stuart-worker workspace=.jj-ws.noindex/agent-digest
