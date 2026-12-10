---
title: "Hand an agent run's transcript to its caller"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T10:56:55.024004+01:00"
---

Problem: src/lib/net/agent.f reports a turn's tool name and tokens only; the model's text, a tool's arguments and its answer reach no caller, and the last turn's answer of a run its spending limit ends is in no request either, so a weak run of a harness cannot be root-caused (Tender's fetcher builder, 2026-12-10). Acceptance: a caller may give an agent a word that gets the run as JSON lines in order: each reply's text, tool and arguments, each tool answer as the window took it, and the ending; a run given none does as today. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/agent-transcript.
