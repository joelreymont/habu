---
title: "MODEL: why the provider cuts a reply at max_messages"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:52:51.958491+01:00"
---

Problem: the Responses API can end a reply incomplete, reason max_messages, after about 100 reasoning items and no function call (two of seven live fetcher builds, 2026-12-10, and 15 of the first 23 replies of one with gpt-6.1-terra at low effort, each 15 to 22 s and about $0.05). AGENT (src/lib/net/agent.f) charges such a reply and asks again, so each cut is paid for and, if our request brings it on, can repeat up to the run's limit. Acceptance: what in the request brings the cut on is known and no longer sent, or it is shown to be nothing of ours; a live run has asked again after a cut and gone on. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/cut-cause.
