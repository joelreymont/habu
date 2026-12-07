---
title: "Count a local binding's read in cells"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:58:49.730718+01:00"
---

Problem: src/core/checker.f LOC-BIND-GROUPS (:22862) takes its need from XG-TN (terms read) while the row counts cells, as XPORT-APPLY did before "Count a wide transport's read in cells": a term of open width such as lq2<n,b> counts one where it holds two, so `{: x y z :}` over it can bind below the definition's inputs without an underflow. Acceptance: the need is counted in cells (XG-CELLS); a program binding locals over a wide term below its inputs is E-INPUT-UNDERFLOW at the same token by load and check, as a test beside TEST-WIDE-ROT-UNDERFLOW. Depends: none. Claim: unassigned.
