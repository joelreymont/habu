---
title: Test a member's keys without walking them byte by byte
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T01:27:50.538678+01:00"
---

Problem: src/lib/sparql/emit-item.f:1332-1335 +TERM-PLACES runs ONE-ELEMENT? and a {} compare on a member's keys text at every search of every compile, though the keys are read once per compile (rec5h-report.txt: 306 searches on q953). Acceptance: the keys tests cost less per search and add no bytes to a member (an 8-byte count field raised four heavy families' peaks by up to 131,072, /home/joel/carl-briefs/zen-load/rec6b-report.txt); statements identical; q953's +TERM-PLACES instructions down; no corpus case slower past 1 in 10,000. Depends: none. Claim: unassigned.
