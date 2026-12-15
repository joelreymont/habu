---
title: "Read a bound subject's latest fact under one predicate inside its fence"
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T09:31:36.798024+01:00"
---

Problem: a GRAPH id:latest triple whose subject an outer VALUES binds and whose predicate is a constant (Tender's KEPT-WRITE, tenderd/graph.f:2190-2205, LATEST-FACT of tender:status) compiles to an OFFSET 0 subquery over knowledge.sparql_fact_latest_rows holding u.ok AND u.s IN (every page id) inside the fence and the constant predicate test outside it, so ok's newest-statement check runs over every statement of every page subject under every predicate, and PostgreSQL rescans the subquery once per outer row (nested loop, loops=50). Cost = rows x all statements of the page's subjects: 59 ms at 12 statements a tender, 5.9 s with one tender holding 40k statements, which timed out the notices loop on prod1 (12-15, Zen's 5 s limit). Evidence: /tmp/kzi/kepthunt (plans */explain.plan, statement from ktext.f, compiled with z/test/compile-many.f on Zen 35197185). Acceptance: such a triple reads only its subject-and-predicate pair's statements (an index lookup per subject, as knowledge.last_active does); the kepthunt statement at S=40k runs under 1 s on the same seed and its plan shows no step growing with the subject's other statements; a SPARQL test that fails without the fix; Habu's SPARQL suites and Zen's server suite rc 0. Depends: none. Claim: agent=latestfix workspace=.jj-ws.noindex/kevin-latestfix.
