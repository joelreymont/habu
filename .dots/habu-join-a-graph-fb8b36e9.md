---
title: Join a GRAPH by arms when its pattern binds g
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T20:22:39.325514+01:00"
---

Problem: +GRAPH (src/lib/sparql/emit-item.f) puts the meet of a variable g that the group binds into the branch's WHERE and drops its triple, so CARRIES? (src/lib/sparql/emit-union.f) fails and LEAVES (emit-item.f) writes that source whole: such a GRAPH over a graph of two or more sources, after a pattern that binds a variable it reads, gets no arms. Acceptance: `?p <urn:t> <urn:k> . GRAPH ?g { ?p ?q ?g }` over a graph of two sources joins each source as its own arm, each meeting g (an emit-test case), with the same answers (a pg EXPECT in src/lib/sparql-test.f). Depends: none. Claim: unassigned.
