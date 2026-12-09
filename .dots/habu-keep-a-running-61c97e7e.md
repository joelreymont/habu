---
title: "Keep a running quotation's intact cells on its throw edge"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:22:03.798676+01:00"
---

Problem: `variable BUF  : IDT ( ^n -- ^n ) dup 0= if 7 throw then ;  : T ( ^n -- ^n ) [: IDT ;] execute dup @ 0= if 5 throw then ;  : U ( -- n ) BUF [: T ;] catch drop @ ;` (/tmp/jerry-seed/v_l.f; v_m.f with `[: dup drop IDT ;]`) is E-STALE-READ, though nothing writes BUF; calling IDT directly loads, and so does `BUF [: IDT ;] catch`. RSEXEC's throw edge (src/core/checker.f) takes every window cell as overwritten and ignores the quotation's intact masks, which CWIN-LIVE computes and RSCATCH uses. Acceptance: v_l and v_m load, by load and check; a quotation that writes BUF before it throws keeps U rejected. Depends: none. Claim: unassigned.
