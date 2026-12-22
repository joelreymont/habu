---
title: "Give OPEN-HELD's generated region an emitter and check"
status: open
priority: 2
issue-type: task
created-at: "2026-12-22T15:18:27.334052+01:00"
---

Problem: src/lib/db.f:1219-1220 marks OPEN-HELD as LEAN GENERATED, but no lean-habu module emits it and no check script or pin names it (rg over lean-habu's .lean, .sh, .py, .f, .tsv at 56f31f28), so the word can be hand-edited unnoticed against the ruling 'Keep Lean as the source; no hand-editing generated words.' Acceptance: OPEN-HELD's text comes from a Lean emitter whose check compares it byte for byte (or, if no model covers it, the markers go and the word is hand-written and pinned like its neighbours), with the reason in the commit. Depends: habu-fold-lean-habu-3116e85e (lands in proof/lean/db). Claim: unassigned.
