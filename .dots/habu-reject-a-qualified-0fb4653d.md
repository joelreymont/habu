---
title: Reject a qualified undefined word in a check
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T08:28:04.074701+01:00"
---

Problem: src/core/checker.f UNSEEN-COVERS? (:16698) answers a qualified PKG:WORD from the open package's, the global and the used wordlists as well as PKG's, so after any top-level renderer in the open package (FSM:DEFINE, evaluate) `check.f --verify-only` defers an undefined ENTROPY:FILL with rc 0 where a load rejects it (kiba sw-usage.f:1317); docs/forth.md:2644 says another package's name still rejects. Acceptance: --verify-only rejects an undefined qualified word of a package the renderer cannot define into, as the load does; a renderer's own products still defer. Depends: none. Claim: unassigned.
