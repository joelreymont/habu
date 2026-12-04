---
title: Count and find case-free substrings in linear time
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T16:37:05.661898+02:00"
---

Problem: src/lib/string.f COUNT-SUB and src/lib/string-option.f CONTAINS-CI? compare the needle at every offset, O(n*m), as FIND-SUB-FROM did before its Two-Way search. Acceptance: both run in time linear in both texts with the same answers; string-test compares them with a naive search and times a repeated-byte case. Depends: none. Claim: agent=otto-linear-counts workspace=.jj-ws.noindex/habu-count-and-find-649c0d57.
