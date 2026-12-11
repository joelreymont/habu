---
title: Read a union slot of several shapes as one column per shape
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T04:55:35.564965+01:00"
---

Problem: where a triple's sources hold one slot in columns of different shapes (/tmp/carl-unkeep3/x-store.json: ?z <urn:r> ?x reads f.q, shape id, and f.r, shape id2), the UNION ALL writes the slot as one generic term column (f.term(u.s) in one arm, f.term2(u.s) in the other), so a FILTER(?z = ?m) or sameTerm with a native ?m is sparql.equal over every pair: unkeep3-rootw and rootstw call it about 2,000 x 3,000 times per outer row and pass 10 s (lane deq, /tmp/carl-deq/master-x.txt), where each arm could compare natively in its own shape (f.q's arm u.s = t6.v2; f.r's arm false, its shape disjoint from ?m's). The split of a variable bound to several columns (emit-expression.f header) already compares per column. Acceptance: such a slot is bound to several columns, one per shape, and the comparison is written per column; rootw and rootstw on x-store.json write no sparql.equal or sparql.sameterm and answer as before; no corpus statement reads more rows or runs slower than mst1's time plus a tenth; a test fails on master. Depends: habu-probe-a-screened-c259564e. With a hashable meet key PostgreSQL hashes the whole inner table once where master's nested loop matched at its first row (unkeep-nat 6 to 20,004 rows on grown); without one, the slow cases run a nested loop over every pair; no form of the meet keeps both plans (hunt /tmp/carl-slh2). A meet each arm probes by index reads neither.
