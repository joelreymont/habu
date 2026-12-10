---
title: "AGENT: ask again when the provider cuts a reply"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:52:51.958491+01:00"
---

Problem: the Responses API can end a reply incomplete, reason max_messages, after about 100 reasoning items and no function call; MODEL throws E-INCOMPLETE and AGENT (src/lib/net/agent.f) lets it end the run, losing all the run has spent (two of seven live fetcher builds, 2026-12-10: gpt-6-astra and gpt-6.1-terra at low effort). Acceptance: a reply the provider cut short is charged and reported, and the turn is asked again until it answers or the spend reaches the limit, in a worker as in its lead; what in the request brings the cut on is known, or shown to be nothing of ours. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-cut.
