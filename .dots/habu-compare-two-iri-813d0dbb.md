---
title: Compare two IRI columns natively
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T18:53:45.557349+01:00"
---

Problem: `?a = ?b` and `?a != ?b` over two variables of one native shape that holds only IRIs build both terms as jsonb and call sparql.equal (src/lib/sparql/emit-expression.f EQUAL+, PAIR-CLASS), where the native columns' equality answers. Acceptance: such a comparison is `a = b` on the native columns wherever the shape maps no two values to one IRI, NULL and unbound as now; answers unchanged. Depends: none.
