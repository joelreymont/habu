---
title: Match a copied variable as its original
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:32:34.739675+01:00"
---

Problem: BIND(?o AS ?y) and SELECT (?o AS ?y) give ?y only ?o's shape, spread and term (src/lib/sparql/emit-alias.f BIND-VALUE, +COPIED), so ?y loses ?o's slot: with a guarded column, FILTER(?y = <c>) compares `(CASE WHEN t1.valued THEN t1.o_ref END) = in($1)`, which no plain index on the column serves and which drops the digest compare; a keyed column loses its key match. Acceptance: a BIND whose value is one variable, read from the same FROM item, writes the statement its query would with ?o in ?y's place, for FILTER =, IN, !=, NOT IN, a join and a VALUES; answers unchanged; every other statement unchanged. Depends: none.
