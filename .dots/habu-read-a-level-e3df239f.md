---
title: "Read a level's surrounding reads once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:37:27.330631+01:00"
---

Problem: +AROUND-READS (src/lib/sparql/emit-reads.f:419) reads the same level cell for each arm through +PART-AHEAD (:398) and +PARTS-AFTER (:409): bindc505's 505 arms make 1,010 calls on 2 distinct parts each (/home/joel/carl-briefs/zen-load/prd-table.txt). Acceptance: computed once per level; calls per distinct at most 1.1 on bindc505; statements identical. Depends: none. Claim: unassigned.
