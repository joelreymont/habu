---
title: Match a whole text in REGEX
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:59:59.124095+01:00"
---

Problem: SCRAPE's LIKE? (src/lib/scrape/mark.f, unlanded commit 708144ab) wraps its pattern as ^(?:P)$ and compiles it twice to match a whole text. Acceptance: LIKE? calls REGEX:COMPILE once and REGEX:WHOLE?, with no wrapper. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/regex-whole.
