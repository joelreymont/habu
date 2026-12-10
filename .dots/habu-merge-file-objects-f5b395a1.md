---
title: "Merge file-objects' build sequences"
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T17:29:37.776419+01:00"
---

Problem: test/file-objects.f pays a fresh builder process about 219 times (TOOL-RUN, BUILD-RUN); the READ, LIST, LINK, TASK, SAMEFILE, ANCHORED, SPAWN, ZIP, KIND and DEVICE sequences each build their own tree cold, warm and unchanged; WARM-GROW grows a hole to 2^48 bytes no crash writes; CROSS-CASE and TARGET-CASE test the Wasm target, not objects. Acceptance: those sequences share one tree's cold, warm and unchanged builds with per-file KEEP/REWRITTEN asserts; WARM-GROW is gone; the Wasm cases run in a Wasm suite; every failure the old cases caught is still caught (a mutant per merged sequence). Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/fobj-merge.
