---
title: Speed Zen corpus query 1627
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T20:46:43.808877+01:00"
---

Problem: Zen corpus query 1627 (1627-1646 are one query) takes about 260 ms on master's emitter, its time spread over parts: a 150 KB statement with 68 parameters that plans in 33-67 ms; a per-predicate facts sub-select of 126-136 ms (15k rows, eight value builders each); label and key lookups that hash every labelled node (12-22 ms each) on a join estimate of 94,010 rows against 1,219; a zen:has+ closure of 70 ms started from all 839 subjects. Its label filter is not the cost. Acceptance: 1627's answer unchanged and its time at or below the cheapest same-answer form measured by hand (208-222 ms); no Zen corpus query slower. Depends: none. Claim: unassigned.
