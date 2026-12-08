---
title: Judge a catch body that fits by what it runs
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T07:10:24.285197+01:00"
---

Problem: `: W ( -- ) [: parse-name drop ;] 5 [: drop drop [: ;] 0 ;] catch drop drop drop ;` never runs the parsing quotation, yet with `TYPED-VARIABLE H [ -- ]`, `: INIT ( -- ) ['] W H ! ;` is rejected E-MISMATCH with `found: [ -- parses ]`; with the body `[: ;]` it is accepted. Likely cause, not proven: CATCH-FITS? (src/core/checker.f) compares the rows with UNIFY-IN, an input-kind unify, so QUOT-PAIR's runs charge treats the live quotation the body's output meets as run. Acceptance: INIT loads, a quotation the body runs still charges its effect, and both are cases in test/catch-stale-suite.f. Depends: none. Claim: unassigned.
