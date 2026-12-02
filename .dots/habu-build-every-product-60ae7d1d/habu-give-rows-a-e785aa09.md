---
title: Give rows a true E-TARGET-WORD help
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.672761+01:00"
---

Problem: E-TARGET-WORD's help says to define the word in a host section (src/compiler/native/definition.f:346-348), which no FUNCTION: row can follow: a row binds the target's OS. Acceptance: a cross-build reaching a row at build time prints a help a program can follow, pinned by test/cross-engine-build.f's FFI-CASE. Depends: none. Claim: unassigned.
