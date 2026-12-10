---
title: Match a whole text in REGEX
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T22:59:59.124095+01:00"
---

Problem: src/lib/regex.f has MATCH? (anywhere in the text) and no whole-text match, so SCRAPE's LIKE? (src/lib/scrape/mark.f) wraps the pattern as ^(?:P)$ and compiles it twice to keep an unbalanced pattern from escaping the wrapper. Acceptance: REGEX exports a whole-text match over a compiled program, with tests; LIKE? uses it with one compile and no wrapper. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/regex-whole.
