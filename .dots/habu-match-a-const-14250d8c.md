---
title: Match a constant measure by its key
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:35:37.429659+01:00"
---

Problem: a `cols` entry takes no `key` (src/lib/sparql/store.f, the `cols` paragraph of the format header), so a store that serves several kinds of object from one source, as Zen's rdf:object source does since Zen 4137c6fc (sql/sparql.sql measure entry), matches a constant against an entry read through a lookup by computing that entry for every candidate row: `?f rdf:object <tender:dated>` reads 3,830 buffers where master's keyed measure source read 7, and the count grows with the base's measure statements (Zen AGENTS.md: a request's cost grows with what it reads, never with its base). Acceptance: a constant matched against such an entry reads only rows whose key the constant lists; Zen's rdf:object constant lookups read at most master's buffers; answers unchanged. Depends: none.
