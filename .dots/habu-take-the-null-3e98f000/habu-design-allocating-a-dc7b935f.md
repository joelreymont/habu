---
title: Make NAME-NEW take the fields zero cannot fill
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T13:35:56.795709+01:00"
---

Problem: once lane 3 rejects storage that starts zero for a type without a zero value, ARENA and HEAP cannot allocate a record with an always-set ^t field (59 of the 73 declarations in Habu) unless the field turns nullable. Requirement: ARENA's NAME-NEW and NAME-NEW-DISPOSE and HEAP's NAME-NEW take, after the arena and before the action, each top-level FIELD of T whose type has no zero value, in declaration order (a nested record is one input); T itself whole when T has no zero value and the declarer cannot call its MAKE; no input otherwise. Every other field starts zero as today, and the dispose action sees the inputs stored. One checker predicate, "zero is a value", shared with lane 3, gives the inputs; the load's effect (src/core/type-family.f:4562-4579) and the verifier's (src/core/checker.f:19988-20005) both read it; the routine child stores each input after its zeroed allocation, so no code sees the record before. No new word. Acceptance: a declaration whose type has a zero value keeps today's effect; Habu's call sites pass their always-set fields; a missing input is the ordinary stack mismatch at the call; the consumers (Zen, Tender, Maki, SAP, kai) told before the install. Depends: Convert Habu's nulls to the maybe-null family.
