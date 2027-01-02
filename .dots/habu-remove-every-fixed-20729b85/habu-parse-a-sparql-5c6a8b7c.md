---
title: Parse a SPARQL query of any size
status: closed
priority: 3
issue-type: task
created-at: "2026-12-29T21:41:55.214045+01:00"
closed-at: "2027-01-02T11:23:01.671960+01:00"
---

Problem: SPARQL:PARSE rejects a query once its parse maps 1 MiB (MOST-MAPPED, src/lib/sparql/syntax.f, by PARSE-MAPPED in parse.f), whatever memory the caller gives a query. A VALUES of 12,785 ids is rejected as wrong syntax (42601); Zen gives a query 64 MiB. Without the limit 400,000 ids parse in 212 ms and 32 MB, growing in line. The message speaks of compiling, which a caller that only parses never does. Tender's queries peak at 64 KiB, so nobody is known to meet it. The compile does need a bound today: it keeps node numbers in 16 bits (emit-plan.f). Acceptance: a parse is bounded only by the memory its caller gives the query, and running out of that is the caller's own memory error, not a syntax error; a VALUES of 100,000 ids parses, and Zen answers it; the compile keeps its node numbers right at any size the parse takes, shown by a test past 65,536 nodes; no new number is set. Depends: a new or changed public word, if it needs one, is Joel's to name. Claim: unassigned.
