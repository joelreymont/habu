---
title: Replace the ARENA NAME t and HEAP NAME t definers with the generic making words
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T20:44:44.959556+02:00"
---

Problem: ARENA (src/core/arena.f) and HEAP (src/core/dynamic-storage.f:218) generate words named after each type, which the checker and the source check must know specially (src/habu/verify-source.f:3051, :4045, :4160; src/habu/interpreter.f:2655). Settled: typed things are made by one set of generic words taking [type]. AGENTS.md minimum rule (2026-12-08): the ARENA and HEAP definers and the words they generate stay for consumers (Maki 145 ARENA declarations, Zen 14, kai 89, SAP 19), rebuilt as ordinary definitions over the generic words. Maki also calls a generated `…-NEW-DISPOSE` on 23 lines in 11 files, for which no typed word exists: ALLOC:NEW (src/lib/allocator.f:79) takes no release action, and ARENA:ALLOC-DISPOSE (src/lib/arena.f:630) answers bytes. Acceptance: a generic word makes a typed record with its release action, tested, and its callers need no cast of their own; ARENA and HEAP generate ordinary definitions over the generic words, so their entries in the checker and the source check are deleted; every consumer declaration loads unchanged; each consumer's warm build equals its cold one. Depends: none. Claim: unassigned.
