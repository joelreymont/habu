---
title: Bind a name only where it is called
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T00:05:02.346839+01:00"
---

Problem: before the walk knows whether a token is a definition's name, a local or a call, the checker binds every token spelled as one of the stack words (LAYOUT-XPORT-TOK? then TOK-CORE-OP?, src/core/checker.f TOK-BEGIN's use and src/core/check-walk.f's), and that lookup can reject the program: with two used packages that both publish a nip, `: GO ( n -- n ) {: nip:n :} nip 1 + ;` is E-USING-AMBIGUOUS, and with a global nip in a file main does not require it is E-UNREQUIRED, where the same program with another name compiles. Acceptance: a local or a definition of any name, the stack words' included, is never looked up as a call; the programs above compile, a real ambiguous or unrequired call is still rejected at its place, and cases say both. Depends: none. Claim: unassigned.
