---
title: "Wasm keeps a loop's index in memory"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T07:20:42.540123+01:00"
---

Problem: src/habu/t0-wasm.f :552, :570-573: every i loads the index from the loop frame and every loop loads, stores and loads the limit, though a Wasm call cannot clobber a function's locals and j is in the same function. Acceptance: a Wasm counted loop keeps its index and limit in function locals; bench-I built for wasm does no loop-frame load or store per turn. Depends: none.
