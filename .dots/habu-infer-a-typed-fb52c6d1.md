---
title: "Infer a typed-local mismatch's input once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T22:54:23.746774+01:00"
---

Problem: for TDLR9 ( SPAN:span<u8> -- n ) {: s:SPAN:span<n> :} s SPAN:LEN the `:}` rejection's inferred line reads 'span:span<t> span:span<u8> -- n', an input the word does not take, where a call-site mismatch infers 'span:span<n> -- n'. Cause unknown; LOC-ANN-BIND-CHECK src/core/checker.f is where the bind fails. Acceptance: the inferred line names only the word's own input; a test asserts it. Depends: none. Claim: unassigned.
