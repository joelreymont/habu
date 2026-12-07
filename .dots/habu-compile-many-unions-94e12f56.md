---
title: Compile many UNIONs in 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T21:52:23.315694+01:00"
---

Problem: src/lib/sparql/syntax.f promises at most 1 MiB for a query of at most 16,384 characters, but a VALUES of 250 variables followed by L pairs { ?x <urn:name> ?uI } UNION { ?x <urn:name> ?wI } maps 1,572,864 bytes at L=25 before it is rejected, GROUP holding about 1.2 MB (measured with /tmp/carl-op's logging allocator). Acceptance: such queries compile in at most 1 MiB or are rejected before they are built; statements unchanged; a heavy family in emit-test.f holds the shape. Depends: none.
