---
title: Compare a settled IF like the variable it chose
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:51:10.755945+01:00"
---

Problem: a settled IF whose value is its variable (FORM-CHOSEN, RESOLVED) gets less than the variable itself outside numeric digests: on a string column IF(ISLITERAL(?o), ?o, 0) = "a" is written as the generic sparql.equal(t.txt_term(t1.o),$1) where ?o = "a" gets t1.o = t.txt($1) AND md5(...); on a keyed IRI column IF(ISIRI(?p), ?p, <urn:z>) = <urn:a> is written k.name_term(t1.c2) = $1 with no key match where ?p = <urn:a> gets t1.c3 = (...)[1]; and its IN is written k.name_term(t1.c2) IN ($1,$2) where ?p IN gets t1.c2 IN (k.name($1),...). Acceptance: each form writes what its variable gets, and emit-test pins the string and keyed IRI = and IN cases. Depends: none. Claim: unassigned.
