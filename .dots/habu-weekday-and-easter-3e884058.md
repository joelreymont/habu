---
title: Weekday and Easter Sunday of a day number
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:39.691940+01:00"
---

Problem: kai schedules work orders skipping weekends and TORSUS's closed days, which are month-day pairs or offsets from Easter Sunday (kai docs/core.md "Rule data"); DATE has YMD>DAYS and DAYS>YMD only. Request: dave for kai, /tmp/dave-habu-decimal-date.md. Acceptance: the ISO weekday (1 Monday .. 7 Sunday) of a day number and the day number of a year's Gregorian Easter Sunday, checked against known dates across centuries; Joel 2026-12-01 named them DATE:DAYS>WEEKDAY ( n -- n ) and DATE:EASTER ( n -- n ), a year to its Easter Sunday's day number. Depends: none.
