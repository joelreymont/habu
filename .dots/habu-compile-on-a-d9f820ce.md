---
title: Compile on a new store as fast as on a held one
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:39:58.227848+01:00"
---

Problem: Zen's SPARQL statements of 22,333 bytes (Tender's similar lots, tenderd/similar.f LIST-QUERY) compile in 6.8-7.0 ms on a store just described and in 3.9 ms on a held one; the cause is not known. Acceptance: a compile on a freshly read store takes what it takes on a held one for the same query, and that query's compile floor is named with its measurement. Depends: none.
