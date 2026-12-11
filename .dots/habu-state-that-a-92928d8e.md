---
title: "State that a shape's out gives NULL for NULL"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T17:01:00.406258+01:00"
---

Problem: the emitter reads a spread as COALESCE of its parts' out terms (+COLUMN-READ src/lib/sparql/emit-binding.f:2007, COALESCE-COLUMNS emit-triple.f:570), which is right only where out(NULL) is NULL, but the store contract (src/lib/sparql/store.f:6-8) does not say so and the corpus fixture's f.term and f.number_term (test/sparql/corpus/fixture.sql:60-71) return a term for NULL: with f.e rows of oi NULL, master's unkeep-min answers 2 rows where the answer is none (hunt ushh, /tmp/carl-ushh). Zen's out functions (zen sql/sparql.sql:107-145) return NULL for NULL. Acceptance: store.f's contract says out gives NULL for NULL; the fixture's and sparql-test's store out functions do, as Zen's do; a sparql-test case whose union slot has a NULL part answers right. Depends: none.
