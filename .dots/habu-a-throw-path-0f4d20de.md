---
title: "A throw path's same-type swap keeps its cells' evidence"
status: open
priority: 2
issue-type: task
created-at: "2026-11-05T15:08:45.240662+02:00"
---

Problem: the checker takes two cells of one type that a callee swapped before throwing as untouched, so after a `catch` a program reads the wrong one with no rejection. `: SWAPFD ( fd fd -- fd fd ) swap -77 throw ; : GO ( fd fd -- n n ) [: SWAPFD ;] catch drop FD>N swap FD>N swap ; 1 >FD 2 >FD GO . .` loads and prints 1 2 (the cells exchanged; unswapped they print 2 1). The same body as a literal, `: GO ( n n -- n n ) [: swap -77 throw ;] catch drop ;`, is rejected E-STALE-READ. src/core/checker.f XMASK-OF (:7191) calls a window cell intact when the throw edge holds the same term there; the likely cause, not traced, is that two declared inputs of one closed type share one term, so a swap leaves the same terms in place. docs/forth.md "Callee throw evidence follows the callable term" (:2999) says a swap loses evidence. Acceptance: GO over SWAPFD is rejected E-STALE-READ, as a swap of two different types is, for `['] SWAPFD catch` too; a callee that leaves both cells alone before it throws keeps its evidence; test/catch-stale-suite.f holds the rejected and the admitted case. Depends: none. Claim: unassigned.
