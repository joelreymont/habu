---
title: "Classify a token's number form once per token"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T03:59:33.670288+01:00"
---

Problem: FLODIG? (src/core/checker.f:12550) with FLODIG-CHAR is 2.00/1.88/2.56% of the loads' instructions and ALLDIG? (:12531) 0.8-1.0%: 70% of calls repeat the same token in one DO-TOK1 step, classified six times via LITERAL-RANGE? (:25925), LITERAL-TOK? (:25936), BIND-TOK (:27045), BIND-SOURCE-CALL (:27077, from DO-TOK-BODY and SPELLED-STEP?) and the tape's KIND (:32918); neither stops at the first character that rules a number out. Measured on Zen, tender, tenderd loads, master 24517f8c (/tmp/jb-real4/out, /tmp/jb-real4/gdb). Acceptance: the token's number class computed once per token and read by every caller (the tape's KIND reading the same answer, so tape and checker agree); the scan stops at the first non-number character; instructions fall accordingly; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none.
