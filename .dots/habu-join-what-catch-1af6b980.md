---
title: Join what catch may leave in a cell
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T01:31:20.097458+01:00"
---

Problem: after a `catch` a cell may hold what was there before or what the body returned, but a quotation there keeps only the first one's knowledge. With `TYPED-VARIABLE KV [ -- ]`, `: T ( -- ) [: ;] [: drop [: parse-name drop ;] ;] catch drop KV ! ;` loads, and KV holds a quotation that parses. `: T ( -- ) [: ;] [: drop [: 5 throw ;] ;] catch drop execute ;  variable BUF  : M ( n -- n ) [: drop T BUF ;] catch drop @ ;  7 M .` loads, reads address 5 and dies with E-MEMORY-FAULT. Acceptance: a quotation in a cell the `catch` leaves has both sides' facts, may throw if either may, and leaves intact only what both do, as after an `if`; both programs are rejected, as cases in test/xt-effect-test.f and test/catch-stale-suite.f. Depends: habu-four-programs-keep-f8c5b3f3. Claim: unassigned.
