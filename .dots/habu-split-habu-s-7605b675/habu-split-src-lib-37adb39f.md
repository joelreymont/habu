---
title: Split src/lib/sparql/syntax-test.f into one file per package
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T22:19:51.103939+01:00"
---

Problem: src/lib/sparql/syntax-test.f defines 2 packages. Acceptance: one file per package, each package's words and their callers unchanged, no behaviour change (the suite passes before and after), its entry leaves the package test's list. Depends: habu-fail-the-suite-3ef51319. Claim: unassigned.
