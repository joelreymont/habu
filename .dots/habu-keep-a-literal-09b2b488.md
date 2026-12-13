---
title: "Keep a literal's fit through a join or an exit"
status: active
priority: 2
issue-type: task
created-at: "2026-12-13T12:05:05.423456+01:00"
---

Problem: master (since the integer-width rule, 8b7a18c7) rejects a literal that reaches a declared fixed-width output through a branch join or an exit, though docs/forth-card.md:239-240 says a literal passes into a declared output when its value fits: `: E ( n -- u8 ) 0 > if 1 else 65 then ;`, `: F ( n -- u8 ) 0 > if 1 exit then 65 ;` and `: G ( u8 n -- u8 ) 0 > if drop 65 then ;` are rejected ("ends with n on the stack; its signature promises u8") while `: D ( -- u8 ) 65 ;` passes; the installed engine accepts all four. Tender's width port meets it at 4 sites (/tmp/kzi/widths/probe/q.f). Acceptance: E, F and G are accepted and `: H ( n -- u8 ) 0 > if 1 else 300 then ;` is still rejected; a test holds all four; every verdict and message unchanged on the 9351 programs; the nine suites pass. Depends: none. Claim: agent=kevin workspace=.jj-ws.noindex/kevin-lit.
