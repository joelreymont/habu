---
title: Walk a nested JSON value in linear time
status: closed
priority: 2
issue-type: task
created-at: "2026-12-24T07:53:49.123459+01:00"
closed-at: "2026-12-26T17:25:12.298677+01:00"
---

Problem: JSON:EACH, EACH-MEMBER, their -WHILE forms, FIND, GET and EACH-LISTED (src/lib/json/value.f:471-675) find where each child container ends by scanning it (NEST-END :378 through VALUE-END and MEMBER-ENDS), so a walk that recurses reads each inner container once for every level above it: the square of the depth. Zen: an XML of 1,000 levels takes 78-87 s to read, 98% of samples in NEST-END (84%) and PLAIN-END (14%); 250 levels 1.6 s against ~0.2 s flat (carl /tmp/carl-jerry-1224d.md). Acceptance: a value of N arrays nested in one another, walked by a word that recurses through JSON:EACH, takes time linear in N at 250, 1,000 and 4,000 levels; flat documents no slower and no new allocation per walked value. Joel 2026-12-24 named JSON:INDEXED ( str ^ARENA:arena -- JSON:value ): checks a text as PARSE does and records each container's end in the arena; the text is copied into the arena with one record per container; JSON:value keeps three cells. Depends: none. Claim: unassigned.
