---
title: "Read a shape's class with the store"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:06:06.720483+01:00"
---

Problem: CLASS? (src/lib/sparql/emit-binding.f:345) compares datatype IRIs on every call though the answer is the shape's: 4.3% of bindc505's compile, 1.5% of Zen's q1388. Acceptance: no IRI compare per compile, every class word answering as before, statements byte-identical. Depends: none.
