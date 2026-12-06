---
title: Join a path alternative by arms
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:22:39.338474+01:00"
---

Problem: ALTERNATIVE (src/lib/sparql/emit-item.f:1102-1106) and EXPAND's | (:1166-1170) compile their UNION's groups while the level's LEVEL-ARMS, set only by TOP-CELL! (src/lib/sparql/emit-union.f:224-234), is false, so PART-READ? (:300-311) reads their parts as no arms. Acceptance: ?s (<p1>|<p2>) ?o over sources of a graph joins by arms as a written UNION of the same two triples does (an emit-test case), with the same answers (a pg EXPECT). Depends: none. Claim: unassigned.
