---
title: "Keep a scope's type marks in its record"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T23:20:58.667620+01:00"
---

Problem: every checker scope saves its family and schema marks on two stacks of their own (TF-RBF in src/core/type-family.f, SCH-RBF in src/core/type-schema.f) pushed and popped in lockstep with the scope's record (RBF-PUSH, RBF-POP-WITH in src/core/check-walk.f); EXT-RESTORE and TYPES-RESTORE, EXT-FINALIZE and TYPES-RELEASE have identical bodies, and RESTORE-TOP's comment says otherwise. Acceptance: the scope's record holds both marks, as a failed load's mark does; the two stacks, their ensures, depths and duplicate restore words are gone. Depends: none. Claim: unassigned.
