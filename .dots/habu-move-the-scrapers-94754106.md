---
title: "Move the scrapers' text marks into scrape/mark.f"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:03:53.147368+01:00"
---

Problem: Tender's fetchers find text that has no structure (a script's source, a javascript: href's arguments, a label in a text) with FOUND, AFTER$, UNTIL$, HAS?, BYTE-AT?, MARK-AT, MARK-FROM and DIGITS-AT? in tenderd/scrape/html.f, and some 18 files cut between two marks or test an id alphabet with their own byte loops (design ~/stuart-runs/vocab/design.md 4.1 scrape/mark.f, step 3). Acceptance: src/lib/scrape/mark.f, package SCRAPE, holds those words unchanged plus BETWEEN$ ( str open close -- str ) and LIKE? ( str pattern -- bool ) over REGEX, with scrape/mark-test.f. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/scrape-mark.
