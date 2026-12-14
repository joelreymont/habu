---
title: Load source-syntax.f where CHECKER-RESOLVE is sealed
status: active
priority: 2
issue-type: task
created-at: "2026-12-14T21:55:29.037877+01:00"
---

Problem: Habu master fails test file-objects since e1949fd1 (Skip looking up numerals and unheld keywords): case Q (test/file-objects.f:1254) builds test/fixtures/file-objects/kept-main.f, whose kept-docs.f -> src/lib/word-docs.f -> src/lib/source-lex.f requires src/lib/source-syntax.f, and its EXPORT CHECKER-RESOLVE:KEYWORD-ID (and BLOCK-OPENER-ID?, BLOCK-CLOSER-ID?) at src/lib/source-syntax.f:39-41 stops the build with E-SEALED-PACKAGE (CHECKER-RESOLVE private and sealed); 'Q: the build exits 0' (file-objects.f:219) gets 70. Log /tmp/kzi/hbz2/suite.log, /tmp/kzi/hbz2/c12-file-objects.log. Blocks the Habu install. Acceptance: the cause named (why a build loads source-syntax.f after CHECKER-RESOLVE is sealed while other loads do not), fixed at it without weakening sealing; file-objects and Habu's suite pass; e1949fd1's own tests still pass. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-hseal.
