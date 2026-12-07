---
title: "Agree where a signature starts: engine, checker, T0"
status: open
priority: 3
issue-type: task
created-at: "2026-10-29T04:44:59.307105+02:00"
---

Problem: the readers disagree on where a stack effect starts. The engine's DEF-SIG-START (src/habu/interpreter.f:1709) takes any `(` byte, while a colon definition needs `(` as a token of its own. `defer D (n -- n )` and a clause `does> (-- n )` are accepted; `: Q (n -- n) 1 + ;` and `: Q () 7 ;` are E-UNDEFINED at the token; `TRUSTED: Q (n -- n) 1 + ;` is rejected by the load and passes `tools/check.f --verify-only`. A `(` followed by a tab or a newline is accepted by all of them. Acceptance: one rule, that an effect starts at a whole `(` token (one followed by a space, tab or newline), is read by one reader for `:`, `defer` and `does>`, in the load and the check; `(n` and `()` are rejected in each place at that token, with a help that says to put a space after `(`; a test holds each form in the load and the check. Depends: none. Claim: unassigned.
