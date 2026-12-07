---
title: Raise a byte limit only for its row
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.309732+01:00"
---

Problem: src/lib/sparql/runtime.sql's `built` raises 54000 on its argument alone, so PostgreSQL raises while planning, even in an arm no row takes, where LCASE, UCASE, CONCAT, ENCODE_FOR_URI, IRI and the count step build past the byte limit from constants; SPARQL gives the error to the row that evaluates it. REGEX and REPLACE take the form of dot aeeef85f. Acceptance: each such call over constants past the limit in an arm never taken answers; a taken one still fails with 54000; held by sparql-test cases that fail on master. Depends: aeeef85f.
