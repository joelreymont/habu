---
title: "Bill a cut reply's cached input"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:34:31.520296+01:00"
---

Problem: src/lib/net/agent.f METERED bills a reply cut at max_messages as 0 cached input (a Tender build, 2026-12-10: two cut replies of about 130k tokens billed $2.65 at the full input rate), which may overstate a run's spend and end it early. Acceptance: a cut reply's cost uses the cached tokens the provider reported for it, shown on a recorded cut reply, or the hunt shows the provider reports none. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/cut-meter.
