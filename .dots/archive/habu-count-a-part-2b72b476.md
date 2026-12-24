---
title: "Count a part's same-name records in linear time"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T06:55:40.593728+01:00"
closed-at: "2026-12-24T07:19:01.198208+01:00"
---

Problem: IDENTIFY (src/habu/linker.f:1051) finds each record's count with one PART-REC call per earlier record of the same name, quadratic in a part's nameless records (measurement /tmp/jerry-bugs/measure-link.md; 0.6% of a warm build's cycles today). Acceptance: each record's count is found in constant time; counts unchanged (images byte-identical). Depends: habu-keep-a-check-410504c2 (same words). Claim: unassigned.
