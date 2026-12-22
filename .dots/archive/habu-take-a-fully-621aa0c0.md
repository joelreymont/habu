---
title: "Take a fully arrived answer before a halt without losing a halted model call's cut"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-22T17:23:29.149865+01:00"
closed-at: "2026-12-22T18:43:15.358640+01:00"
---

Problem: since Habu ad83efb0 Zen's server.py case translate-ahead fails intermittently (candidate e50f89b4 3/6, ad83efb0 fails, its parent 7c046fb4 0/8, installed 3006a385 0/5): in the halted part one translate is answered and the stalled one cancelled but the third window is never sent, or the peer's gone never comes (batch 74 qualification 2026-12-22, reproducer /tmp/jerry-batch74/evidence/tastep.sh). It holds the next install. Acceptance: root cause found and fixed in Habu; translate-ahead passes 8 of 8 under the fixed engine. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-tarca (root-cause hunt running).
