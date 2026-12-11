---
title: Plan a DISTINCT over a wide star in linear time
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:06:56.223677+01:00"
---

Problem: SELECT DISTINCT * over a star of zen:has patterns (7 columns a variable, sparql-test's ZEN-STORE) plans in time growing with about the cube of its columns: n=50 104 ms, 100 710 ms, 169 3,339 ms, 200 5,372 ms (planning memory 20,688 to 91,545 KB; /tmp/fable-grj2 probes), at sizes master accepts; the cause is not found. Acceptance: the cause named from the planner's work, and a DISTINCT over n patterns planning in time that grows no faster than n times the plain star's at the same n, answers equal. Depends: none. Claim: unassigned.
