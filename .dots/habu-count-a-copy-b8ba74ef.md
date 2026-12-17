---
title: Count a copy word that is called as a call in CALLS?
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:07:21.798357+01:00"
---

Problem: src/habu/t0.f CALLS? answers no call for every copy word, but a copy word whose last step compares with no if/while/until after it is called (REPLAYED? false), so loops such as AT-OFF, HOLDERS and REBASE (`i REG? ...`) count as leaf loops: their kept facts and entry-built addresses die at that call and the back edge rebuilds them, +4 instructions an iteration in AT-OFF and 12 engine words larger after change ynsnoxxp; homes and ADDR-AGAIN? read CALLS? too. Acceptance: CALLS? answers a call exactly when the mention compiles to one (REPLAYED?'s rule); the 9351 programs identical; x86-64 and Wasm output byte-identical or each difference explained; the Zen load's instructions not higher. Depends: none.
