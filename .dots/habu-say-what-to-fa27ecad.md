---
title: "Say what to do when a stale row's cell is dropped"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T01:55:12.725862+01:00"
---

Problem: E-STALE-READ's help for a cell taken from a catch's stale row says to bind the value to a local before the catch or drop the cell, but the rejected token is that drop: '( R [ R -- R ] -- ) catch drop drop' gets that advice from the installed engine (rv-habucatch-report.md, 'Already wrong before this change', in maki .jj-ws.noindex/tim/.out/lane, 2026-12-13). Acceptance: the help names what admits the read (the success arm's test of the status, as 'catch dup 0<> if throw then', or binding before the catch) and never the rejected token's own action, held by the diagnostic test that checks E-STALE-READ's text. Depends: none. Claim: unassigned.
