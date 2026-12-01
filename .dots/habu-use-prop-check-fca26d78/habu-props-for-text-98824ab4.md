---
title: Properties for text formats
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.413646+01:00"
---

Problem: REGEX, ZIP, XML refill, UTF8 scalar decoding and MAP are tested by hand-picked inputs: no REGEX check against a backtracking model, no ZIP edit sequences, no XML read at every refill size, no UTF8 case per byte class, no MAP key lengths across ROOM. Acceptance: one property each against a model built in the test. Depends: none.
