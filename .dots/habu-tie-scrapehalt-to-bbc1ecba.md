---
title: "Tie ScrapeHalt to REQUEST's table"
status: active
priority: 2
issue-type: task
created-at: "2026-12-18T11:47:28.241661+01:00"
---

Problem: src/lib/scrape/run.f's REQUEST is an FSM:DEFINE, yet spec/ScrapeHalt.tla re-models it by hand (PaceStop, PaceGo, Tried, Spend) and run-test.f has no TABLE-IS-MODEL, so a change to REQUEST's lines fails nothing (Fable review 2026-12-18). Acceptance: ScrapeHalt reads REQUEST's generated table as Clearance reads STAGES', and a moved REQUEST line fails a check. Depends: habu-cut-scrapehalt-to-d486ba7a. Claim: agent=stuart workspace=.jj-ws.noindex/stuart-shtable
