---
title: Refuse a char operand of more than one byte
status: active
priority: 2
issue-type: task
created-at: "2026-12-15T19:52:08.890342+01:00"
---

Problem: `[char] \"` and `char \"` take their operand's first byte (src/habu/t0.f DO-CHAR, src/core/checker.f CHAR-LIT-TOK), so a quote written with a backslash before it gives 92, the backslash, without a word: a generated Tender fetcher scanned JSON arrays with it and never ended an array holding a backslash, failing 2.5% of eislv's notices. Acceptance: the checker and the engine refuse a char or [char] operand longer than one byte, naming the operand and how to spell a quote and a backslash; a regression test shows `[char] \"` refused and `[char] "` giving 34; every tree's existing uses still load. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/char-one.
