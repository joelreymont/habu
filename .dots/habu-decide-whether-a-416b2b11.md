---
title: "Decide whether a scope step's input walk may accept a variable its own unify bound"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T09:51:13.230458+01:00"
---

Problem: the forall input walk (FORALL-INPUT-VAR* and FORALL-PRIOR-STEP? in src/core/checker.f, reached from FORALL-OPEN-VALID? / FORALL-OPEN-CHECK at a scope-introducing step) stops at a variable the call's own unify bound and accepts it (traced while fixing dot habu-read-a-chain-4e371b30, commit 531a05ed); whether a scope may open over a type the same call just bound is not stated in the code. Acceptance: the rule from the code and the scope design (docs/forth.md's scope section), and either a program that the current walk wrongly accepts with the fix and a checker-soundness test, or the reason it is right written as the walk's comment; the 9351 programs identical unless a difference is shown to be the fix. Depends: none.
