---
title: "Move the scrapers' address words into scrape/url.f"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:18:08.430336+01:00"
---

Problem: Tender's fetchers build and read addresses with tenderd/scrape/url.f's words and the host and path words fetch.f holds (now private in Habu's scrape/run.f), and each joins relative hrefs, reads a query member and cuts a path segment with its own copy (design ~/stuart-runs/vocab/design.md 4.1 scrape/url.f, step 4). Acceptance: src/lib/scrape/url.f, package SCRAPE, holds URL-RESET, URL+, URL$, SEGMENT-AT, FILE-TYPE$, FILE-NAME$, NAMEABLE?, HOST$, PATH$, PATH-BYTES, TARGET-PATH$, FORM-RESET, FORM+FIELD, FORM$ moved with their behaviour, run.f requiring it rather than keeping its own copies; new RESOLVE$, QUERY$, AFTER-PATH$ and FORM-INPUTS; scrape/url-test.f with the final-dot host, relative Location and query-stopping path cases. Depends: habu-give-the-scraping-5166514e. Claim: agent=worker workspace=.jj-ws.noindex/scrape-url.
