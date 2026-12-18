---
title: "Make a scrape run's session a named machine"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T13:05:42.528548+01:00"
---

Problem: src/lib/scrape/run.f's RUN-SESSION-ON is set in four words (SESSION-OPEN, SESSION-GIVE, DETACH, SESSION-CLOSE) and tested in ten, with no named machine, and since ScrapeHalt was cut to one task no spec models sessions (norbert's TLC review of ScrapeHalt, 2026-12-18). Acceptance: a design names the session's states, inputs and transitions as an FSM:DEFINE table that run.f's session words step, with the spec that reads it; then the lanes it names land. Depends: none. Claim: unassigned.
