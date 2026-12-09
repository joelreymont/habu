---
title: Bound the latest-assertion scan by its id test
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T12:09:57.638154+01:00"
---

Problem: zq-tender.jsonl:2134 (a node's newest zen:has assertion: FILTER NOT EXISTS one with ?fxi > ?fi) runs 103 ms on master 7bc75d2f against neubau's carl_load36u: the NOT EXISTS scans quad_active (s,p,id) by s alone, estimated 1 row against 1,053, and q_2.id > q.id stays a Join Filter that removes 554,931 rows over 1,053 loops; the IN-list array lane ran it in 6.2 ms only by another index choice under the same misestimate. Acceptance: the NOT EXISTS reads by index only the rows its id test keeps; answers equal; no Zen corpus statement slower. Depends: none.
