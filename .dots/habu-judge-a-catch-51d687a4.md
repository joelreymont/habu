---
title: Judge a catch body that fits by what it runs
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:10:24.285197+01:00"
---

Problem: `: W ( -- ) [: parse-name drop ;] 5 [: drop drop [: ;] 0 ;] catch drop drop drop ;` never runs the parsing quotation, yet with `TYPED-VARIABLE H [ -- ]`, `: INIT ( -- ) ['] W H ! ;` is rejected E-MISMATCH with `found: [ -- parses ]`. Cause: RSCATCH's fit, CATCH-FITS? (src/core/checker.f, `DCUR @ QTT @ Q>DOUT UNIFY-IN`), meets the live row and the body's output with an input-kind unify, so QUOT-PAIR pairs them as role D2 with `runs` true and charges W the live quotation's facts (INH-ADD), and writes them into the body's output quotation; saving and restoring INHSET around the fit makes INIT load. The fit meets the two paths a catch leaves (the throw's and the body's), so it is a join, made by copy as the other joins are after twznmouq ("Give a join a quotation of its own"); RSCATCH's second UNIFY-IN (the `fit 0= miss 0= and` branch) meets the same rows. Acceptance: INIT loads; a body that runs a parsing quotation (`[: drop drop [: parse-name drop ;] execute [: ;] 0 ;]`) is still charged it; both are cases in test/catch-stale-suite.f. Depends: twznmouq on master. Claim: unassigned.
