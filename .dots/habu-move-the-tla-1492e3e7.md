---
title: Move the TLA+ specs to proof/tla and the Lean proofs to proof/lean
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T14:48:16.655759+01:00"
---

Problem: Joel 2026-12-22 (tim's Maki session): "put it in proofs/lean and proofs/tla", then "maybe proof, not proofs"; Maki's spec/ moves to proof/tla. Habu keeps TLA+ specs in spec/ and Lean proofs in proof/orient2 and proof/triangle. Acceptance: spec/ is proof/tla and the Lean proofs are under proof/lean, with every citation of the old paths moved (AGENTS.md, docs, test/spec-cite-test.f and its suite entry, .dots, tools, other repositories' reads of Habu's paths: census first and stop on one not on its main); spec-cites passes. Depends: the mapped spill's landing (it edits spec/README.md). Claim: agent=jerry.
