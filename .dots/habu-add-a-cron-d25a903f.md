---
title: Add a CRON package
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T14:18:11.706136+02:00"
---

Problem: Niwa's workflows run on schedules of five crontab(5) fields in UTC (niwa docs/design.md 'Workflows'), and Habu has no schedule parser. Acceptance: package CRON parses five fields (numbers, ranges, lists, steps, month and day names, crontab's day-of-month/day-of-week either-match rule), refuses an invalid one with a reason naming the field, and answers the first minute strictly after an epoch second the schedule names; its test covers each field form, month ends, leap days, the either-match rule and refusals. Depends: none. Claim: agent=otto-cron workspace=.jj-ws.noindex/habu-add-a-cron-d25a903f.
