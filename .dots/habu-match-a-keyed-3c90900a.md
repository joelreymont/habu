---
title: "Match a keyed term's key in sameTerm"
status: open
priority: 2
issue-type: task
created-at: "2026-12-12T01:26:20.855171+01:00"
---

Problem: on keyed bindings, sameTerm(?p, <urn:a>) writes only u.predicate IS NOT NULL per arm, where ?p = <urn:a> writes the key match u.p = (E'{1}'::bigint[])[1]; and sameTerm(?w, "x") on a keyed text slot writes sparql.sameterm(k.text_term(t1.c2), $1) with no key match (probe /tmp/carl-stqf/tool/q.f with IN-STORE and IN-KEYS; outputs q2.fix, q2.master). Acceptance: sameTerm of a keyed variable and a constant writes the key match = writes, answers equal on the corpus fixtures, no corpus statement reads more rows. Depends: none.
