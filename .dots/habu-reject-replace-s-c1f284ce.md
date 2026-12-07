---
title: "Reject REPLACE's bad pattern with a group-naming replacement while planning"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:22:40.827839+01:00"
---

Problem: regex_operand's trial compile (src/lib/sparql/runtime.sql, regexp_like) compiles without captures, while regexp_replace compiles with them whenever the replacement names a group ($1-$9), so a constant pattern only that compile rejects, such as '[^\\w\\W](abcdefgh(?:.?){255}(?:.?){255}(?:.?){200})' with '$1', is judged per row: no row answers nothing, a row answers 0A000. Acceptance: with a constant pattern and a constant replacement, that rejection comes while the query is planned, with or without rows; one compile per row stays; a test shows it. Depends: none.
