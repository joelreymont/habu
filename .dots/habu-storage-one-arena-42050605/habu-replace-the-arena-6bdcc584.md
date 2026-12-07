---
title: Replace the ARENA NAME t and HEAP NAME t definers with the generic making words
status: open
priority: 2
issue-type: task
created-at: "2026-11-11T20:44:44.959556+02:00"
---

Problem: ARENA (src/core/arena.f) and HEAP (src/core/dynamic-storage.f:218) generate words named after each type, which the checker and the source check must know specially (src/habu/verify-source.f:3051, :4045, :4160; src/habu/interpreter.f:2655). Settled: typed things are made by one set of generic words taking [type], and both definers go. Declarations to convert: Habu about 50 ARENA (odata/metadata.f 22, json-schema.f 11) and about 14 HEAP, tests included; Zen 4 ARENA (src/jobs/worker.f) and 10 HEAP in 5 files; Maki 145 ARENA in 41 files; Tender none. Maki also calls a generated `…-NEW-DISPOSE` on 23 lines in 11 files, for which no typed word exists: ALLOC:NEW (src/lib/allocator.f:79) takes no release action, and ARENA:ALLOC-DISPOSE (src/lib/arena.f:630) answers bytes. Acceptance: a generic word makes a typed record with its release action, tested, and its callers need no cast of their own; no ARENA or HEAP declaration is left in the four repositories; the definers and their entries in the checker and the source check are deleted; each consumer's warm build equals its cold one. Depends: none. Claim: unassigned.
