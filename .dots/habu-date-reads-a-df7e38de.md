---
title: DATE reads a 12-hour time
status: active
priority: 2
issue-type: task
created-at: "2026-12-16T14:35:17.290505+01:00"
---

Problem: Tender's fedconnect and undp fetchers each read an HH:MM AM or PM time by hand (Tender dot Tender-one-12-hour-2dee0646); reading a 12-hour clock belongs to dates generally. Acceptance: DATE has one word that reads HH:MM AM or HH:MM PM as seconds into the day, NONE on any other text, tested at 12 AM, 12 PM, 01 and 11 of each half and every malformed shape. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/date-12h.
