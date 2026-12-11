---
title: Decide an equality across disjoint roots while compiling
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T16:43:26.335951+01:00"
---

Problem: store.f:34 makes different shapes' terms disjoint unless one is within the other, yet an = or sameTerm between two native columns of disjoint IRI shapes compiles to sparql.equal over every pair: on /tmp/carl-deq/noq-store.json (x-store.json without f.q; shapes id and id2 disjoint) unkeep3-rootw (/tmp/carl-uf9/q) writes sparql.equal(f.term2(t3.s),f.term(t2.s)) inside its EXISTS nest, about 2,000 x 3,000 calls per outer row (lane deq, /tmp/carl-deq/master-noq.txt). Acceptance: such a comparison is decided while compiling: in a condition `=` and sameTerm are false and `!=` the operands' bound test; elsewhere NULL where an operand is unbound, else false (true for `!=`); rootw and rootstw on noq-store.json write no sparql.equal or sparql.sameterm; a test fails on master. Depends: none. Claim: unassigned.
