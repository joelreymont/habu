---
title: Probe a SPARQL text column by an indexed digest
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:18:26.067167+01:00"
---

Problem: a bare text object without a predicate (Zen: ?f rdf:object "Machine 17 runs engine 17") compiles to t1.o_text = c, a Seq Scan of the quad table (22 ms on the sized fixture, growing with quads), though Zen indexes md5(o_text) (quad_pt): md5(t1.o_text) = md5(c) AND t1.o_text = c takes 0.03 ms. The store description has no way to name a digest form for a text column. Acceptance: a description can name a text column's indexed digest, the compiler probes by it, that query uses the index, answers unchanged. Depends: none.
