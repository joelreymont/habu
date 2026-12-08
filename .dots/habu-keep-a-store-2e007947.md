---
title: "Keep a store's host SQL from reading the compiler's columns"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:39:02.709904+01:00"
blocks:
  - habu-reject-a-host-51c9b68c
---

Problem: the compiler writes unqualified columns and short qualifiers around a store's host SQL (u. at src/lib/sparql/emit-triple.f:1450, p. and k/e at emit-walk.f:900-1153, a.v at emit-expression.f:363). Host text where they are in scope, such as a LATERAL call's arguments or a correlated subquery, can name them and read the compiler's column in place of its own: a store from= `hns.lbl(v0)` answered 'call of 51'. The store read rejects only the compiler's relation names (habu-reject-a-host-51c9b68c). Acceptance: no host text a store can write reads a column or qualifier the compiler wrote, either rejected at the store read with its place and fix or out of its reach by construction, and an emit-test check ties the compiler's names to that rule. Depends: habu-reject-a-host-51c9b68c.
