---
title: Name the packages of src/lib/sparql after their files
status: closed
priority: 2
issue-type: task
created-at: "2026-12-10T22:23:39.211607+01:00"
closed-at: "2026-12-11T00:19:21.161070+01:00"
---

Problem: 37 files in src/lib/sparql define a package not named after the file, or none: src/lib/sparql/emit-aggregate.f src/lib/sparql/emit-alias.f src/lib/sparql/emit-arms.f src/lib/sparql/emit-binding.f src/lib/sparql/emit-branch-aggregate.f src/lib/sparql/emit-candidate.f src/lib/sparql/emit-expression.f src/lib/sparql/emit-filter.f src/lib/sparql/emit-fold.f src/lib/sparql/emit-item.f src/lib/sparql/emit-narrow.f src/lib/sparql/emit-parameter.f src/lib/sparql/emit-plan.f src/lib/sparql/emit-prune.f src/lib/sparql/emit-reads.f src/lib/sparql/emit-table.f src/lib/sparql/emit-triple.f src/lib/sparql/emit-union.f src/lib/sparql/emit-walk.f src/lib/sparql/emit.f src/lib/sparql/expression.f src/lib/sparql/iri.f src/lib/sparql/lex.f src/lib/sparql/parse.f src/lib/sparql/pattern.f src/lib/sparql/region.f src/lib/sparql/results-test.f src/lib/sparql/results.f src/lib/sparql/runtime-test.f src/lib/sparql/segs.f src/lib/sparql/statement.f src/lib/sparql/store-test.f src/lib/sparql/store.f src/lib/sparql/syntax.f src/lib/sparql/terms.f src/lib/sparql/validate.f src/lib/sparql/write.f. Acceptance: as the parent's (habu-name-each-habu-ed72c281): one package per file named after it, consumer-called words kept or moved in the one notified install, root words kept visible, the suite passing before and after, entries leaving the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
