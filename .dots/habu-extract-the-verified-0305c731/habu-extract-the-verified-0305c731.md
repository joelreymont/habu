---
title: Extract the verified core from Lean proofs
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:23:00.150243+01:00"
---

Goal (the user 2026-12-22, on the plan below: "make it happen!"): generated Habu code proved to do what its Lean definition does, where a wrong answer is silent, costly and beyond what tests reach (~20k lines of Habu, ~5%, plus Zen's storage and query-rewrite cores). Order: the verified extractor first, then (1) all of DB and Zen's record layer, (2) the coordination machines with TLA+ specs, (3) decoders of untrusted bytes, (4) exact numeric kernels; (5) Zen's SPARQL rewrites are carl's, in Zen. Every extracted word matches its hand-written speed (the user: no slowdown on the hot path; allocations on it are smells). Not now: the checker and tier 0. Acceptance: each child closed. Depends: habu-fold-lean-habu-3116e85e. Claim: agent=jerry.
