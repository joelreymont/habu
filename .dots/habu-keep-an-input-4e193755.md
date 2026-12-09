---
title: "Keep an input's facts through a quotation that passes it on"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:13:44.668612+01:00"
---

Problem: `variable BUF  : ID ( a -- a ) ;  : T ( ^n -- ^n ) [: ID ;] execute dup @ 0= if 5 throw then ;  : U ( -- n ) BUF [: T ;] catch drop @ ;` is E-STALE-READ at U's `@`, though T writes nothing; with `[: ID ;] execute` removed it loads, and `[: BUF SAME ;] execute` with `: SAME ( a a -- a ) drop ;` is the same. The input cell T was given is not seeded before the call that runs the quotation, so what comes back is not known to be it. Acceptance: both load, by load and check; a quotation that writes BUF keeps U rejected. Depends: none. Claim: unassigned.
