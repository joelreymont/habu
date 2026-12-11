---
title: "Plan a nest of positive EXISTS as one group"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.589542+01:00"
---

Problem: PostgreSQL's planning of a nest of sub-SELECTs grows with the square of its depth (about 11.5 KB x d^2 on Zen's read of quad): an EXISTS nest 169 deep plans in 311,456 KB (exists) and 683,437 KB (exists-filtered), the same triples and FILTERs in one EXISTS group (exists-filters) in 63,224 KB; a level's width is not the cause (every level at 8 members or fewer plans in 85% to 110% of today's memory). Design /home/joel/carl-briefs/zen-load/lvl-design-out.md. Acceptance: a positive FILTER EXISTS that is a whole conjunct of an EXISTS group, its own group only triple patterns without paths and FILTERs, joins that group: exists and exists-filtered 169 plan within 64 MB with KB-ON on the test store and within 1.2 times exists-filters on Zen's schema; no statement without an EXISTS directly in an EXISTS changes; no Zen corpus statement slower. Depends: none.
