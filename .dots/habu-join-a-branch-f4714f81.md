---
title: "Join a branch's GRAPH nest by arms"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:57:41.771039+01:00"
---

Problem: EXACT-ARM? (src/lib/sparql/emit-union.f) stops at a branch's second GRAPH when a GRAPH nest sits beside other members: {A} UNION { ?p <b> ?k . GRAPH <g1> { GRAPH <g2> {B} } } keeps one table where its spelled-out form joins by arms. Acceptance: both spellings write the same statement; answers unchanged. Depends: 16e24bf8.
