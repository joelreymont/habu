---
title: "Move the scrapers' text marks into scrape/mark.f"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:03:53.147368+01:00"
blocks:
  - habu-give-the-scraping-5166514e
---

Problem: Tender's fetchers find text that has no structure (a script's source, a javascript: href's arguments, a label in a text) with FOUND, AFTER$, UNTIL$, HAS?, BYTE-AT?, MARK-AT, MARK-FROM and DIGITS-AT? in tenderd/scrape/html.f, and some 18 files cut between two marks or test an id alphabet with their own byte loops (design ~/stuart-runs/vocab/design.md 4.1 scrape/mark.f, step 3). AFTER$, UNTIL$ and MARK-AT fail an absent mark through Tender's NO-MARK (tenderd/scrape/html.f), which logs a line naming the run's last request, records LAST-FAULT$ and throws E-FEED: in Habu that is scrape/run.f's FAIL, so this follows run.f. DIGITS-AT? is in tenderd/scrape/contract.f. Acceptance: src/lib/scrape/mark.f, package SCRAPE, holds those words unchanged plus BETWEEN$ ( str open close -- str ) and LIKE? ( str pattern -- bool ) over REGEX, with scrape/mark-test.f. Depends: habu-give-the-scraping-5166514e. Claim: agent=worker workspace=.jj-ws.noindex/scrape-mark.
