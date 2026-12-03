---
title: "Read a date's year, month and day"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:57:09.326494+01:00"
---

Problem: YEAR, MONTH and DAY answer unbound for xsd:date, xsd:gYear and xsd:gYearMonth terms (src/lib/sparql/runtime.sql sparql.clock, sparql.date_time), and every date Zen stores is one, so FILTER(YEAR(?d) = 2025) answers nothing without a word. Acceptance: YEAR takes xsd:dateTime, xsd:date, xsd:gYear and xsd:gYearMonth, MONTH xsd:dateTime, xsd:date and xsd:gYearMonth, DAY xsd:dateTime and xsd:date (SPARQL 1.2 for xsd:date); every vendored W3C case passes as before. Depends: none.
