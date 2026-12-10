---
title: Place Wasm units through the shared layer
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T03:56:24.921913+01:00"
---

Problem: T0's Wasm emitter (src/habu/t0-wasm.f) does not go through src/habu/t0-place.f as arm64 and x86-64 do: it appends to its own SINK (:88-102), closes a unit by patching in place (CLOSE :244-254), and keeps its own FRAME-CELLS, REC-CELLS, ENV, SLOTS (:327) and BODY-EMPTY (:627). So no Wasm slot store is ever cut (`local.set 22/23` with no `local.get` in `: LT1 ( ^n n -- n ) {: a:^ bytes:n :} a @ {: at:n :} at bytes + a ! at ;`), and the frame layer exists twice. Acceptance: one placement layer serves all three targets; Wasm cuts the stores of slots no load reads as arm64 and x86-64 do. Depends: none. Claim: unassigned.
