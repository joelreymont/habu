---
title: Pass and keep float values in float registers on arm64
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T14:22:36.677116+01:00"
---

Problem: tier 0 on arm64 passes every cell, floats included, in x9-x15 and keeps no float local in a register across a call (homes are integer only), so float code moves across register files at every call and reloads float locals from slots (Maki codegap causes 3 and 4: ORIENT2's six coordinates, INCIRCLE's eight, DE-BOOR's t across LERP). Design to start from: tim's /home/joel/Work/maki/.jj-ws.noindex/tim/.out/lane/floatcall-design.md (part A: pass values with a per-cell float mask in the register shape, the units trailer and STEP-CALL; part B: float homes d8-d15 saved by catch). Acceptance: x86-64 and Wasm output byte-identical while x86-64 work waits (catch's float saves arm64-only, no x86-64 image layout change); part B sized on Maki's kernels before it is built; Maki's kernels bit-identical and faster, the Zen load's instructions and cycles not higher; the 9351 programs identical. Depends: habu-make-a-replay-9685b5b8 (held-cell lanes touch homes).
