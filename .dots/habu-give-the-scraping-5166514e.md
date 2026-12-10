---
title: Give the scraping client a run record in scrape/run.f
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:03:53.270886+01:00"
---

Problem: Tender's scraping client (tenderd/scrape/fetch.f, contract.f's generic failure codes) keeps its state in slot-indexed process storage sized by a fixed count (tenderd/scrape/slot.f MAX-LISTERS, MAX-RUNS, RUN-CELLS:, RUN-BUFFER:), which no Habu library may do, so the client cannot move to Habu as it is (design ~/stuart-runs/vocab/design.md 1.1, 4.1 scrape/run.f, step 4). Acceptance: src/lib/scrape/run.f, package SCRAPE: a run record a caller owns (RUN-OPEN, RUN-CLOSE, IN-RUN binding a task-local current run) holding the page and document buffers, address and form builders, kept header block, pace, deadline, last request and an arena freed when the bound quotation ends; the client's host words, requests, answer words (HEADER$, MEDIA$, SERVED-NAME$, HEADERS$, LOCATION$, COOKIE$) and failures (codes unchanged, FAIL, KEEP$) over it; a hermetic scrape/run-test.f. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/scrape-run.
