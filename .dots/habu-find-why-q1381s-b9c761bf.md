---
title: "Find why q1381s lists a group's items twice"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T07:02:19.567407+01:00"
---

Problem: on Tender's similar-lots query (q1381s, ppass's l1385.rq), with LIVE-RECS keeping each item's list (commit 'List an item's live records once'), 24 LIVE-OF calls (10,355 instructions) still list items at addresses listed about 1.2 M instructions earlier, first through LOOKUPS-OF and KEYED-SUBJECT?, items 216 bytes apart: the group's items are likely built a second time. Acceptance: the cause is found and, where a group's items are built twice, each is built once, every corpus statement's SQL byte-identical. Depends: none.
