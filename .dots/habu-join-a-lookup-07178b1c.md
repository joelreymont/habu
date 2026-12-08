---
title: Join a lookup only where the statement reads it
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T22:28:48.295353+01:00"
---

Problem: a slot with a `lookup` gets its LEFT JOIN in the relation's FROM the first time its value is written (src/lib/sparql/emit-binding.f +LOOKUP-JOIN, from +COLUMN-SQL, reached by emit-triple.f +SLOT for every variable occurrence), whether or not the statement reads that value: on a `notnull` lookup slot, SELECT ?s WHERE { ?s ?p ?o }, a GROUP BY ?p count, DISTINCT ?s ?p and the semi form all write LEFT JOIN t.pl AS t1p that nothing reads (emit-test.f stores LOOKUP-NOTNULL-STORE). Acceptance: a lookup's join is written only where the statement reads its alias; statements that read it unchanged; emit-test holds a case of each form above. Depends: none.
