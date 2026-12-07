---
title: Bound a statement by what PostgreSQL plans
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:48:15.909497+01:00"
---

Problem: the compiler bounds its own memory and each level's join search, not the statement's size, and a UNION writes every column in each of its branches: a VALUES of 480 variables in a UNION of 800 empty branches, within 16,384 characters, compiles to 8,014,961 bytes of SQL, which PostgreSQL parses and plans in memory that grows with its text. Zen's corpus writes at most 100,066 bytes. Acceptance: a query whose statement is longer than a stated size is rejected at compile, from the count src/lib/sparql/emit.f EMIT takes before it writes the statement; the size is the largest power of two at which the heaviest statements measured parse and plan within SEARCH-BUDGET's 64 MB, checked beside sparql-test's planner-memory test; no corpus query is rejected. Depends: habu-bound-a-nest-845af3f9.
