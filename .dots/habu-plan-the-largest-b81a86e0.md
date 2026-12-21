---
title: Plan the largest OPTIONAL and early-EXISTS shapes in 64 MB
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T04:37:07.422468+01:00"
---

Problem: the largest query the compile limits accept of three shapes needs more than LARGEST-PLANS's 64 MB (src/lib/sparql-test.f) for PostgreSQL to plan: n OPTIONALs of zen:has beside one (largest accepted n=225, 80,060 KB), a chain of n nested OPTIONALs (n=152, planning passes the statement timeout), and n zen:has each in a FILTER EXISTS of the one before (n=74, 304,726 KB); measured with the read limits of 1dc140d4 (Reject a statement on its compile's size, not its reads); the shapes as written: `SELECT * WHERE { ?s <zen:has> ?o0` then n `OPTIONAL { ?s <zen:has> ?oI }`; `SELECT * WHERE { ?s ?p ?o` then n `OPTIONAL { ?s <zen:has> ?oI`, each inside the one before; `SELECT * WHERE { ?s <zen:has> ?o0` then n `FILTER EXISTS { ?oI <zen:has> ?oJ BIND(UCASE(STR(?oJ)) AS ?uJ) FILTER(?uJ != "")` with J = I+1, each inside the one before. Acceptance: each shape at its largest accepted n plans within 64 MB, as LARGEST-PLANS cases in sparql-test.f; no accepted maximum goes down. Depends: none.
