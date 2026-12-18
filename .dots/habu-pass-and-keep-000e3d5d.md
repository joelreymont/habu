---
title: Pass and keep float values in float registers on arm64
status: active
priority: 2
issue-type: task
created-at: "2026-12-17T14:22:36.677116+01:00"
---

Problem: tier 0 on arm64 passes every cell, floats included, in x9-x15 and keeps no float local in a register across a call (homes are integer only), so float code moves across register files at every call and reloads float locals from slots (Maki codegap causes 3 and 4: ORIENT2's six coordinates, INCIRCLE's eight, DE-BOOR's t across LERP). Design to start from: tim's /home/joel/Work/maki/.jj-ws.noindex/tim/.out/lane/floatcall-design.md (part A: pass values with a per-cell float mask in the register shape, the units trailer and STEP-CALL; part B: float homes d8-d15 saved by catch). Part B is not built: sized on Maki's kernels it saves nothing or costs instructions (float homes' saves at every frame entry and catch outweigh the reloads; /tmp/jb-floatsize/report). Acceptance: part A in two commits, the shape and step formats with every float mask 0 (code unchanged on every target), then the masks set; x86-64 and Wasm code unchanged (they pass no cells in registers); Maki's kernels bit-identical and faster, the Zen load's instructions and cycles not higher; the 9351 programs identical; Habu's suites pass on spark and pulsar. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-fpass.
