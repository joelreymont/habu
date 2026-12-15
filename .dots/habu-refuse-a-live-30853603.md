---
title: Refuse a live reply that reports no usage
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T10:54:57.020770+01:00"
---

Problem: src/lib/net/model.f ACCEPT-USAGE leaves a call's counts at zero after CLEAR-COUNTS when a provider's live reply carries no usage object, so the reply costs nothing; an AGENT turn that then calls no tool, an unknown one or a plain one ending more goes back to asking at no cost, forever, past the spending limit (spec/Agent.tla's header states this premise, from norbert's TLC review). Acceptance: MODEL ends a live reply with no usage as the provider's fault, with an error that names the provider, the model and the missing usage, apart from a journal replay, which keeps its recorded counts; a case shows each; Agent.tla's header drops the premise and spec/README.md's AGENT section with it. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/no-usage.
