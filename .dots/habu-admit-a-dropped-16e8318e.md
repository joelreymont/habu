---
title: Test the admitted drop of an option after catch
status: open
priority: 2
issue-type: task
created-at: "2026-11-06T15:25:52.611709+02:00"
---

Problem: the checker admits dropping a stale `option<n>` whose argument was open when the caught body took it, and no test holds that. With `require src/lib/adt/option.f` and `: P ( option<n> -- option<n> ) drop 0 dup 0= if -1 throw then OPTION:SOME ;`, `: X ( -- option<n> ) OPTION:NONE [: P ;] catch {: code:n :} code 0<> if drop code throw then ;` loads, and so does X with `['] P catch`. docs/forth.md "Linear and multi-cell values respect the stale boundary" (:3009) admits the drop of a stale value that is not linear. test/catch-stale-suite.f CS-INLINE-RT (:417) covers only `5 OPTION:SOME`, whose width is known before the catch. Acceptance: test/catch-stale-suite.f holds both forms of X as admitted, runs one to show that the cells beneath the option survive the drop, and holds the same shape over a linear value as rejected. Depends: none. Claim: unassigned.
