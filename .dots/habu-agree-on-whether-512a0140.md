---
title: Agree on whether a Wasm dbase@ call is a tail
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T10:06:07.416281+01:00"
---

Problem: src/habu/t0.f TAIL-TOKEN? answers that a `dbase@` the Wasm emitter lowers as a call is never a tail, while DO-CALL may still make that call a tail branch, so frame-use prediction can be wrong for it on Wasm (speed only; not measured; found by the abs-inline lane, e9493540). Acceptance: TAIL-TOKEN? and DO-CALL give one answer for such a call (read from the same predicate); Wasm programs' bytes change only where the frame was mispredicted, measured on the Wasm suites. Depends: none.
