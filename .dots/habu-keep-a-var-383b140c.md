---
title: "Keep a variable's declared letter in inferred"
status: open
priority: 2
issue-type: task
created-at: "2026-11-18T13:56:47.449468+01:00"
---

Problem: a rejection names one signature variable with two letters. `: TWO ( ^a ^a -- n ) drop drop 0 ;  : S2 ( bool ^z -- n ) TWO ;` prints declared `bool ^z -- n` beside inferred `bool ^a -- n`; its expected and found lines use `^z`.

Cause: binding makes the callee's variable the root, and `VAR-NAME-NEW` (src/core/render.f:110) names a variable by its root's stored letter.

Acceptance: inferred names a declared variable with its declared letter, here `bool ^z -- n`; a test pins S2's notes and fails first.

Depends: none. Claim: unassigned.
