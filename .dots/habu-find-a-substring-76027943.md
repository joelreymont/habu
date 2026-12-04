---
title: Find a substring in linear time
status: active
priority: 2
issue-type: task
created-at: "2026-12-04T16:19:34.628573+02:00"
---

Problem: src/lib/string-option.f's FIND-SUB-FROM compares naively, so a haystack and needle of repeated bytes take time quadratic in their length (200 KB against 100 KB took 1.3 s; about 30 s at 1 MiB), reached by JMESPath's contains over text from a connector. Acceptance: FIND-SUB and FIND-SUB-FROM answer the same offsets in time linear in the haystack and needle (Two-Way or KMP), with a test timing the repeated-byte case. Depends: none. Claim: agent=otto-findsub workspace=.jj-ws.noindex/habu-find-a-substring-76027943.
