---
title: Read instants and dates by pattern in DATE
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:02:31.692639+01:00"
---

Problem: src/lib/date.f reads a date as YYYY-MM-DD and an instant in UTC only, so Tender's fetchers hold about ten date parsers in 30 files and an RFC 3339 reader of their own (census, 2026-12-10). Acceptance: DATE:PARSE-INSTANT reads an RFC 3339 instant with its offset, and DATE:PARSE-FORMAT a day by a pattern of day, month, year and month names, with date-test.f cases from the texts those parsers read. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/date-format.
